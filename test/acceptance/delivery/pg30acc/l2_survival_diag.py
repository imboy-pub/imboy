#!/usr/bin/env python3
"""L2 租约条目在 PG 停库/恢复前后是否存活（仅隔离验收栈；不改 TTL、不改系统时钟）。

对照设计：A 连接对 81002、81003 两个 peer 各签发一张 C2C 租约后断开；停库→恢复
全程不触碰 81003（只读 L2），随后同 token 新连接 B 对两个 peer 首发。
  - 81003 条目在停库/恢复后是否仍在、issued_at 是否不变；
  - B 首发 L2 的 issued_at 是否仍是 A 时刻（复用）还是被重签。
用法: python3 l2_survival_diag.py <out_dir>
环境: ACC_DIR, WS_URL, PG_CONTAINER_ID, ACC_NODE, ACC_COOKIE, PG30_RPC, HTTP_URL
"""
import asyncio
import datetime
import json
import os
import subprocess
import sys
import time
import urllib.request

import websockets

ACC = os.environ.get("ACC_DIR", "/private/tmp/imboy-rel30-acc")
WS = os.environ.get("WS_URL", "ws://127.0.0.1:19381/api/v1/ws")
HTTP = os.environ.get("HTTP_URL", "http://127.0.0.1:19381")
PG_ID = os.environ["PG_CONTAINER_ID"]
NODE = os.environ.get("ACC_NODE", "imboy-acc@127.0.0.1")
COOKIE = os.environ["ACC_COOKIE"]
RPC = os.environ.get("PG30_RPC", os.path.join(os.path.dirname(os.path.abspath(__file__)), "lease_wall_rpc.escript"))
ACTOR, ACTOR_DID = "81001", "88011"
PEERS = ("81002", "81003")
OUT = sys.argv[1]
os.makedirs(OUT, exist_ok=True)
SEQ = [0]
T0 = [None]


def emit(event, **kw):
    rel = None if T0[0] is None else round((time.monotonic() - T0[0]) * 1000)
    rec = {"ts": datetime.datetime.now(datetime.timezone.utc).isoformat(timespec="milliseconds")
           .replace("+00:00", "Z"), "t_ms": rel, "event": event, **kw}
    line = json.dumps(rec, ensure_ascii=False)
    print(line, flush=True)
    with open(os.path.join(OUT, "diag.jsonl"), "a", encoding="utf-8") as fh:
        fh.write(line + "\n")


def rpc(*args):
    proc = subprocess.run(["escript", RPC, NODE, COOKIE, *args],
                          capture_output=True, text=True, timeout=90)
    lines = [ln for ln in proc.stdout.splitlines() if ln.strip() and not ln.startswith("%")]
    return lines[-1] if lines else ""


def l2_all(tag):
    for peer in PEERS:
        emit("l2", tag=tag, peer=peer, result=rpc("l2", f"{ACC}/alice1.token", peer))


async def connect():
    with open(f"{ACC}/alice1.token", encoding="utf-8") as fh:
        token = fh.read().strip()
    headers = {"authorization": f"Bearer {token}", "did": ACTOR_DID, "cos": "mac", "vsn": "1.0.0"}
    ws = await websockets.connect(WS, additional_headers=headers,
                                  subprotocols=["imboy-json", "text"],
                                  ping_interval=10, ping_timeout=20, max_size=10 * 1024 * 1024)
    emit("connected", role="alice1", did=ACTOR_DID)
    return ws


async def send_c2c(ws, peer):
    SEQ[0] += 1
    rid = f"pg30sv-c2c-{SEQ[0]}-{int(time.time() * 1000)}"
    frame = {"id": rid, "type": "C2C", "from": ACTOR, "to": peer, "msg_type": "text",
             "created_at": int(time.time() * 1000), "payload": {"content": f"pg30 l2 survival {SEQ[0]}"}}
    await ws.send(json.dumps(frame))
    deadline = time.monotonic() + 15
    while time.monotonic() < deadline:
        raw = await asyncio.wait_for(ws.recv(), timeout=max(deadline - time.monotonic(), 0.1))
        try:
            got = json.loads(raw) if isinstance(raw, str) and raw[:1] == "{" else None
        except ValueError:
            got = None
        if isinstance(got, dict) and got.get("type") == "C2C_SERVER_ACK" and got.get("in_reply_to") == rid:
            emit("c2c_ack", to=peer, id=rid)
            return
    emit("c2c_no_ack", to=peer, id=rid)


def docker(*args):
    proc = subprocess.run(["docker", *args], capture_output=True, text=True, timeout=120)
    return proc.returncode


def pg_running():
    proc = subprocess.run(["docker", "inspect", "--format", "{{.State.Running}}", PG_ID],
                          capture_output=True, text=True, timeout=30)
    return proc.stdout.strip() == "true"


def wait_ready(limit=240):
    deadline = time.monotonic() + limit
    while time.monotonic() < deadline:
        try:
            with urllib.request.urlopen(f"{HTTP}/readyz", timeout=3) as resp:
                if resp.status == 200:
                    return True
        except Exception:  # noqa: BLE001
            pass
        time.sleep(2)
    return False


async def run():
    emit("start", mode="l2_survival", pg_container=PG_ID)
    emit("rpc_env", result=rpc("env"))
    T0[0] = time.monotonic()
    a = await connect()
    for peer in PEERS:
        await send_c2c(a, peer)
    l2_all("after_a_issued")
    await a.close()
    emit("a_closed")

    docker("stop", "--time", "15", PG_ID)
    emit("pg_stopped", running=pg_running())
    await asyncio.sleep(10)
    l2_all("outage_10s")

    docker("start", PG_ID)
    emit("backend_ready", ok=await asyncio.to_thread(wait_ready), running=pg_running())
    l2_all("after_recovery_ready")
    await asyncio.sleep(20)
    l2_all("after_recovery_20s")

    b = await connect()
    for peer in PEERS:
        await send_c2c(b, peer)
        l2_all(f"after_b_first_send_{peer}")
    await b.close()
    emit("diag_complete")


def main():
    try:
        asyncio.run(run())
    finally:
        if not pg_running():
            emit("restore_pg_start", rc=docker("start", PG_ID))


if __name__ == "__main__":
    main()
