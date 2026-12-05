#!/usr/bin/env python3
"""Observe C2C ACKs and online delivery through an externally controlled test PG outage.

Start with a healthy test backend, two dedicated plaintext-enabled test accounts
and its actual PG endpoint. See test/README.md. JSON lines go to stdout.
"""
import argparse
import asyncio
import base64
import hashlib
import http.client
import json
import os
import sys
import time
import uuid
from urllib.parse import urlencode, urlsplit

from psycopg import AsyncConnection, Error as PGError, pq
from websockets.asyncio.client import connect


def emit(event, **fields):
    print(json.dumps({"event": event, "time": time.time(), **fields}), flush=True)


async def readiness():
    # PQping uses the same libpq connection environment as the warm-up query.
    state = await asyncio.to_thread(pq.PGconn.ping, b"connect_timeout=2")
    if state == pq.Ping.NO_ATTEMPT:
        raise RuntimeError("invalid PG connection parameters")
    return state


async def verify_pg_target(mid):
    # Bind the endpoint to the actual backend by locating the unique warm-up
    # message in any storage tier before the drill owner injects the outage.
    sql = """SELECT EXISTS (
        SELECT 1 FROM public.msg_store_staging WHERE type='c2c' AND msg_id=%s
        UNION ALL SELECT 1 FROM public.msg_c2c WHERE msg_id=%s
        UNION ALL SELECT 1 FROM public.msg_store WHERE chat_type='c2c' AND msg_id=%s
    )"""
    async with (asyncio.timeout(30), await AsyncConnection.connect(
        connect_timeout=3, autocommit=True, options="-c default_transaction_read_only=on -c statement_timeout=5000"
    ) as conn):
        while True:
            cursor = await conn.execute(sql, (mid, mid, mid))
            if (await cursor.fetchone()) == (True,):
                return
            await asyncio.sleep(0.5)


def client(url, token, did):
    return connect(url, subprotocols=["imboy-json"], open_timeout=8, additional_headers={
        "authorization": f"Bearer {token}", "did": did, "cos": "mac", "vsn": "1.0.0",
    })


RECEIPT_TIMEOUT = 8


async def matching(ws, mid, direction):
    # A late reply can explain a failure, but can never satisfy the ACK deadline.
    windows = (False, True) if direction == "C2C_SERVER_ACK" else (False,)
    for late in windows:
        try:
            async with asyncio.timeout(RECEIPT_TIMEOUT):
                async for raw in ws:
                    try:
                        msg = json.loads(raw)
                    except (ValueError, UnicodeError):
                        continue
                    if not isinstance(msg, dict):
                        continue
                    if (direction == "C2C_SERVER_ACK" and msg.get("id") == ""
                            and msg.get("type") == "S2C" and msg.get("action") == "service_unavailable"):
                        # Socket-level control has no message correlation. Keep waiting for the ACK.
                        emit("sender_unavailable", awaiting_id=mid, after_deadline=late)
                    if msg.get("id") != mid:
                        continue
                    received = msg.get("type")
                    if received == "S2C":
                        action = msg.get("action")
                        valid = isinstance(action, str) and len(action) <= 64 and action.isascii() and action.isidentifier()
                        name = action if valid else "<invalid>"
                        emit("s2c_rejection", id=mid, action=name, expected=direction, after_deadline=late)
                        raise RuntimeError(f"expected {direction} for {mid}, received S2C action={name}")
                    if received != direction:
                        raise RuntimeError(f"expected {direction} for {mid}, received {received!r}")
                    if late:
                        raise RuntimeError(f"{direction} arrived after deadline for {mid}")
                    return msg
                raise RuntimeError(f"socket closed before {direction} for {mid}")
        except TimeoutError:
            if not late:
                emit("receipt_timeout", id=mid, expected=direction, seconds=RECEIPT_TIMEOUT)
    raise RuntimeError(f"no {direction} for {mid} within {RECEIPT_TIMEOUT}s")


def sequence(msg):
    seq = msg.get("conv_seq")
    if type(seq) is int and seq > 0:
        return seq
    if isinstance(seq, str) and seq.isascii() and seq.isdecimal() and int(seq) > 0:
        return int(seq)
    raise RuntimeError(f"invalid conversation sequence on {msg['id']}")


async def exchange(sender, receiver, a_uid, b_uid, b_did, phase, retry):
    mid = uuid.uuid4().hex
    payload = {"content": "mvp03/" + mid}
    frame = json.dumps({"id": mid, "type": "C2C", "from": a_uid, "to": b_uid,
                        "msg_type": "text", "payload": payload, "created_at": int(time.time() * 1000)})
    emit("send", phase=phase, id=mid, payload_sha256=hashlib.sha256(payload["content"].encode()).hexdigest())
    await sender.send(frame)
    ack = await matching(sender, mid, "C2C_SERVER_ACK")
    seq = sequence(ack)
    if ack.get("in_reply_to") != mid:
        raise RuntimeError(f"uncorrelated ACK for {mid}")
    emit("server_ack", phase=phase, id=mid, conv_seq=seq)
    delivery = await matching(receiver, mid, "C2C")
    if (sequence(delivery) != seq or str(delivery.get("from")) != a_uid or
            str(delivery.get("to")) != b_uid or delivery.get("msg_type") != "text" or
            (delivery.get("payload") or {}).get("content") != payload["content"]):
        raise RuntimeError(f"recipient envelope differs for {mid}")
    await receiver.send(f"CLIENT_ACK,C2C,{mid},{b_did}")
    emit("online_delivery", phase=phase, id=mid, conv_seq=seq)
    if retry:
        await sender.send(frame)
        replay = await matching(sender, mid, "C2C_SERVER_ACK")
        if replay.get("in_reply_to") != mid or sequence(replay) != seq:
            raise RuntimeError(f"same-id retry returned a different receipt for {mid}")
        emit("retry_ack", phase=phase, id=mid, conv_seq=seq)
    return mid, seq


def require_device_claims(token, uid, did):
    # The backend verifies the signature. This checks the intended fixture identity
    # against the credential sent on both transports, without logging any claims.
    try:
        _, payload, _ = token.split(".")
        claims = json.loads(base64.urlsafe_b64decode(payload + "=" * (-len(payload) % 4)))
        if str(claims["uid"]) == uid and claims["did"] == did and claims["sub"] == "tk":
            return
    except (KeyError, TypeError, ValueError):
        pass
    raise ValueError("offline mode requires Bob's device-bound native access tokens to match UID and DID")


def offline_request(ws_url, token, did, ids=None):
    """Use the Flutter client's device-scoped endpoints on the same backend."""
    url = urlsplit(ws_url)
    connection = http.client.HTTPSConnection if url.scheme == "wss" else http.client.HTTPConnection
    conn = connection(url.hostname, url.port, timeout=8)
    headers = {"authorization": f"Bearer {token}", "did": did, "cos": "mac", "vsn": "1.0.0"}
    try:
        if ids is None:
            query = urlencode({"limit": 100, "did": did})
            conn.request("GET", "/api/v1/msg/offline?" + query, headers=headers)
        else:
            headers["content-type"] = "application/json"
            body = json.dumps({"type": "c2c", "msg_ids": ids, "did": did})
            conn.request("POST", "/api/v1/msg/offline_ack", body=body, headers=headers)
        resp = conn.getresponse()
        if resp.status != 200:
            raise RuntimeError(f"offline {'GET' if ids is None else 'ACK'} HTTP {resp.status}")
        data = json.load(resp)
    finally:
        conn.close()
    if data.get("code") != 0:
        raise RuntimeError(f"offline API returned code {data.get('code')!r}")
    if ids is not None:
        if data["payload"].get("processed_count") != len(ids):
            raise RuntimeError("offline ACK count differs")
        return
    page = data["payload"]["c2c"]
    if not isinstance(page["list"], list) or type(page["has_more"]) is not bool:
        raise RuntimeError("invalid offline C2C page")
    return page


async def catch_up(url, token, did, a_uid, b_uid, expected, phase, timeout):
    # The dedicated device stays disconnected while its other device receives and ACKs.
    # Reconnect first, then exercise Flutter's ordinary pull / per-device ACK loop.
    completed = 0
    async with asyncio.timeout(timeout), client(url, token, did) as ws:
        if ws.subprotocol != "imboy-json":
            raise RuntimeError("offline device must reconnect with imboy-json")
        while True:
            page = await asyncio.to_thread(offline_request, url, token, did)
            rows = page["list"]
            if not rows:
                if page["has_more"]:
                    raise RuntimeError("offline API reports more C2C with an empty page")
                if completed == len(expected):
                    break
                await asyncio.sleep(0.5)
                continue
            ids = []
            for row in rows:
                if completed + len(ids) >= len(expected):
                    raise RuntimeError("dedicated offline device has unexpected or already ACKed C2C")
                mid, seq = expected[completed + len(ids)]
                if (row.get("msg_id") != mid or sequence(row) != seq or str(row.get("from")) != a_uid or
                        str(row.get("to")) != b_uid or row.get("msg_type") != "text" or
                        (row.get("payload") or {}).get("content") != "mvp03/" + mid):
                    raise RuntimeError(f"offline order, identity, sequence or payload differs for {mid}")
                ids.append(mid)
                emit("offline_delivery", phase=phase, id=mid, conv_seq=seq)
            # Only ACK this run's verified messages and only on the offline device.
            await asyncio.to_thread(offline_request, url, token, did, ids)
            completed += len(ids)
            emit("offline_batch_ack", phase=phase, count=len(ids))
    emit("offline_device_drained", phase=phase, count=completed)


async def observe_outage(start, seconds, chat_finished):
    previous = start
    while True:
        state = await readiness()
        now = time.monotonic()
        if state != pq.Ping.NO_RESPONSE:
            raise RuntimeError(f"PG became reachable after {now - start:.2f}s (PQping={int(state)})")
        if now - previous > 5:
            raise RuntimeError("PG sampling gap exceeded 5s")
        emit("pg_no_response", elapsed_seconds=round(now - start, 3))
        if now - start >= seconds and chat_finished.is_set():
            return now - start
        previous = now
        await asyncio.sleep(1)


async def run(args):
    a_uid, b_uid = os.environ["ALICE_UID"], os.environ["BOB_UID"]
    b_did = os.environ["BOB_DID"]
    if a_uid == b_uid:
        raise ValueError("two distinct test accounts required")
    offline = args.offline
    if offline:
        second_did, second_token = os.environ["BOB_OFFLINE_DID"], os.environ["BOB_OFFLINE_TOKEN"]
        if not second_did or not second_token or second_did == b_did or second_token == os.environ["BOB_TOKEN"]:
            raise ValueError("Bob's offline device requires its own registered DID and device token")
        require_device_claims(os.environ["BOB_TOKEN"], b_uid, b_did)
        require_device_claims(second_token, b_uid, second_did)
        if args.seconds < 7:
            raise ValueError("--offline requires at least 7 seconds for three or more messages")
    if await readiness() != pq.Ping.OK:
        raise RuntimeError("configured PG must accept connections before the outage")
    async with (client(args.ws, os.environ["ALICE_TOKEN"], os.environ["ALICE_DID"]) as sender,
                client(args.ws, os.environ["BOB_TOKEN"], b_did) as receiver):
        if sender.subprotocol != "imboy-json" or receiver.subprotocol != "imboy-json":
            raise RuntimeError("IMBoy JSON WebSocket subprotocol required")
        peers = sender, receiver, a_uid, b_uid, b_did
        if offline:
            replay_args = args.ws, second_token, second_did, a_uid, b_uid
            await catch_up(*replay_args, [], "initial", args.recovery_wait)
        mid, last = await exchange(*peers, "warmup", False)
        await verify_pg_target(mid)
        if offline:
            controls = [(mid, last)]
            for _ in range(2):
                entry = await exchange(*peers, "warmup", False)
                if entry[1] != last + 1:
                    raise RuntimeError("noncontiguous healthy control conversation")
                controls.append(entry)
                last = entry[1]
            await catch_up(*replay_args, controls, "healthy_control", args.recovery_wait)
            pending = []
        emit("ready_for_test_pg_stop", warmup_id=mid)
        # During an orderly shutdown PQping may alternate between rejecting
        # and no response. Start the clock after two consecutive quiet samples.
        async with asyncio.timeout(args.wait):
            quiet_samples = 0
            while quiet_samples < 2:
                await asyncio.sleep(0.25)
                if await readiness() == pq.Ping.NO_RESPONSE:
                    quiet_samples += 1
                else:
                    quiet_samples = 0
        start = time.monotonic()
        emit("outage_start")
        count = 0
        last_send = start
        chat_finished = asyncio.Event()
        async with asyncio.TaskGroup() as group:
            sample = group.create_task(observe_outage(start, args.seconds, chat_finished))
            while time.monotonic() - start < args.seconds:
                now = time.monotonic()
                if now - last_send > 20:
                    raise RuntimeError("chat traffic gap exceeded 20s")
                last_send = now
                mid, seq = await exchange(*peers, "outage", count == 0)
                if seq != last + 1:
                    raise RuntimeError(f"noncontiguous dedicated conversation: {last} -> {seq}")
                if offline:
                    pending.append((mid, seq))
                count += 1
                last = seq
                await asyncio.sleep(min(3, max(0, args.seconds - (time.monotonic() - start))))
            chat_finished.set()
        if not count or time.monotonic() - last_send > 20:
            raise RuntimeError("insufficient chat traffic near end of observation")
        emit("online_probe_pass", messages=count, observed_seconds=round(sample.result(), 3))
    if offline:
        if len(pending) < 3:
            raise RuntimeError("fewer than three outage messages to verify offline")
        emit("ready_for_test_pg_restore", expected=len(pending))
        async with asyncio.timeout(args.recovery_wait):
            while await readiness() != pq.Ping.OK:
                await asyncio.sleep(0.5)
        await catch_up(*replay_args, pending, "after_pg_recovery", args.recovery_wait)
        emit("offline_probe_pass", messages=len(pending), observed_seconds=round(sample.result(), 3))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--ws", required=True, help="test Backend WebSocket URL")
    parser.add_argument("--seconds", type=int, default=1800, help="PG outage duration, default 1800")
    parser.add_argument("--wait", type=int, default=120, help="seconds to wait for fault injection")
    parser.add_argument("--offline", action="store_true", help="also check per-device catch-up after PG recovery")
    parser.add_argument("--recovery-wait", type=int, default=120, help="time limit for PG recovery and each offline phase")
    args = parser.parse_args()
    if min(args.seconds, args.wait, args.recovery_wait) <= 0:
        parser.error("time limits must be positive")
    try:
        asyncio.run(run(args))
    except ExceptionGroup as group:
        for exc in group.exceptions:
            print(f"FAIL: {type(exc).__name__}: {exc}", file=sys.stderr)
        return 1
    except (KeyError, OSError, PGError, RuntimeError, ValueError, TimeoutError) as exc:
        print(f"FAIL: {type(exc).__name__}: {exc}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
