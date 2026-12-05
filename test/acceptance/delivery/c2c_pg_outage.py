#!/usr/bin/env python3
"""Observe C2C ACKs and online delivery through an externally controlled test PG outage.

Start with a healthy test backend, two dedicated plaintext-enabled test accounts
and its actual PG endpoint. See test/README.md. JSON lines go to stdout.
"""
import argparse
import asyncio
import hashlib
import json
import os
import sys
import time
import uuid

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


async def matching(ws, mid, direction):
    async with asyncio.timeout(8):
        async for raw in ws:
            try:
                msg = json.loads(raw)
            except (ValueError, UnicodeError):
                continue
            if not isinstance(msg, dict) or msg.get("id") != mid:
                continue
            if msg.get("type") != direction:
                raise RuntimeError(f"expected {direction} for {mid}, received {msg.get('type')!r}")
            return msg
    raise RuntimeError(f"socket closed before {direction} for {mid}")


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
    if await readiness() != pq.Ping.OK:
        raise RuntimeError("configured PG must accept connections before the outage")
    async with (client(args.ws, os.environ["ALICE_TOKEN"], os.environ["ALICE_DID"]) as sender,
                client(args.ws, os.environ["BOB_TOKEN"], b_did) as receiver):
        if sender.subprotocol != "imboy-json" or receiver.subprotocol != "imboy-json":
            raise RuntimeError("IMBoy JSON WebSocket subprotocol required")
        peers = sender, receiver, a_uid, b_uid, b_did
        mid, last = await exchange(*peers, "warmup", False)
        await verify_pg_target(mid)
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
                _, seq = await exchange(*peers, "outage", count == 0)
                if seq != last + 1:
                    raise RuntimeError(f"noncontiguous dedicated conversation: {last} -> {seq}")
                count += 1
                last = seq
                await asyncio.sleep(min(3, max(0, args.seconds - (time.monotonic() - start))))
            chat_finished.set()
        if not count or time.monotonic() - last_send > 20:
            raise RuntimeError("insufficient chat traffic near end of observation")
        emit("online_probe_pass", messages=count, observed_seconds=round(sample.result(), 3))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--ws", required=True, help="test Backend WebSocket URL")
    parser.add_argument("--seconds", type=int, default=1800, help="PG outage duration, default 1800")
    parser.add_argument("--wait", type=int, default=120, help="seconds to wait for fault injection")
    args = parser.parse_args()
    if min(args.seconds, args.wait) <= 0:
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
