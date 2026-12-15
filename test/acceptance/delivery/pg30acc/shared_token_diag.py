#!/usr/bin/env python3
"""同 token 并发第二连接是否淘汰共享的 L2 租约条目（仅隔离验收栈；只读 L2，不停库）。

背景：真实 1800s 跑中，侧车 alice 与引擎 ALICE2 同时用同一 token（同 did）在线；
Sid=sha256(token) 使两者共享 L2 键。本脚本复现该形态：
  S 连接首发 C2C → 签发并写入 L2；
  E（同 token 并发第二连接）首发 C2C → 是否复用、S 是否收到被踢/通知帧；
  E 突然断开 → L2 是否仍在；
  S2（同 token 新连接）首发 → issued_at 不变=复用 / 变化=重签。
用法: python3 shared_token_diag.py <out_dir>
环境: ACC_DIR, WS_URL, ACC_NODE, ACC_COOKIE, PG30_RPC
"""
import asyncio
import datetime
import json
import os
import subprocess
import sys
import time

import websockets

ACC = os.environ.get("ACC_DIR", "/private/tmp/imboy-rel30-acc")
WS = os.environ.get("WS_URL", "ws://127.0.0.1:19381/api/v1/ws")
NODE = os.environ.get("ACC_NODE", "imboy-acc@127.0.0.1")
COOKIE = os.environ["ACC_COOKIE"]
RPC = os.environ.get("PG30_RPC", os.path.join(os.path.dirname(os.path.abspath(__file__)), "lease_wall_rpc.escript"))
ROLE, ACTOR, DID, PEER = "alice2", "81001", "88021", "81002"
OUT = sys.argv[1]
os.makedirs(OUT, exist_ok=True)
SEQ = [0]


def emit(event, **kw):
    line = json.dumps({"ts": datetime.datetime.now(datetime.timezone.utc)
                       .isoformat(timespec="milliseconds").replace("+00:00", "Z"),
                       "event": event, **kw}, ensure_ascii=False)
    print(line, flush=True)
    with open(os.path.join(OUT, "diag.jsonl"), "a", encoding="utf-8") as fh:
        fh.write(line + "\n")


def rpc(*args):
    proc = subprocess.run(["escript", RPC, NODE, COOKIE, *args],
                          capture_output=True, text=True, timeout=90)
    lines = [ln for ln in proc.stdout.splitlines() if ln.strip() and not ln.startswith("%")]
    return lines[-1] if lines else ""


def l2(tag):
    emit("l2", tag=tag, result=rpc("l2", f"{ACC}/{ROLE}.token", PEER))


async def connect():
    with open(f"{ACC}/{ROLE}.token", encoding="utf-8") as fh:
        token = fh.read().strip()
    headers = {"authorization": f"Bearer {token}", "did": DID, "cos": "mac", "vsn": "1.0.0"}
    ws = await websockets.connect(WS, additional_headers=headers,
                                  subprotocols=["imboy-json", "text"],
                                  ping_interval=10, ping_timeout=20, max_size=10 * 1024 * 1024)
    emit("connected", role=ROLE, did=DID)
    return ws


def brief(raw):
    try:
        got = json.loads(raw) if isinstance(raw, str) and raw[:1] == "{" else None
    except ValueError:
        got = None
    return got


async def send_c2c(ws, tag):
    SEQ[0] += 1
    rid = f"pg30sh-c2c-{SEQ[0]}-{int(time.time() * 1000)}"
    await ws.send(json.dumps({"id": rid, "type": "C2C", "from": ACTOR, "to": PEER, "msg_type": "text",
                              "created_at": int(time.time() * 1000),
                              "payload": {"content": f"pg30 shared token {SEQ[0]}"}}))
    deadline = time.monotonic() + 15
    while time.monotonic() < deadline:
        try:
            raw = await asyncio.wait_for(ws.recv(), timeout=max(deadline - time.monotonic(), 0.1))
        except (TimeoutError, asyncio.TimeoutError):
            break
        got = brief(raw)
        if isinstance(got, dict) and rid in (got.get("in_reply_to"), got.get("id")):
            emit("reply", tag=tag, to=PEER, type=got.get("type"), action=got.get("action"),
                 status=got.get("status"), reason=got.get("reason"))
            return
    emit("no_reply", tag=tag, id=rid)


async def drain(ws, seconds, tag):
    """读取并记录该连接在此期间收到的帧摘要（不等待特定应答）。"""
    end = time.monotonic() + seconds
    while time.monotonic() < end:
        try:
            raw = await asyncio.wait_for(ws.recv(), timeout=max(end - time.monotonic(), 0.05))
        except (TimeoutError, asyncio.TimeoutError):
            return
        except websockets.exceptions.ConnectionClosed as err:
            emit("closed", tag=tag, code=getattr(err.rcvd, "code", None) if err.rcvd else None,
                 reason=getattr(err.rcvd, "reason", None) if err.rcvd else None)
            return
        got = brief(raw)
        emit("recv", tag=tag, type=(got or {}).get("type"), action=(got or {}).get("action"),
             status=(got or {}).get("status"))


async def run():
    emit("start", mode="shared_token_l2", role=ROLE, did=DID)
    l2("before_anything")
    s = await connect()
    await send_c2c(s, "S_first_c2c")
    l2("after_S_first_c2c")

    e = await connect()
    await send_c2c(e, "E_first_c2c_same_token")
    l2("after_E_first_c2c")
    await drain(s, 3, "S_after_E_attach")
    await send_c2c(s, "S_second_c2c_while_E_alive")
    l2("after_S_second_c2c")

    # 模拟被杀：直接中止底层 TCP（不发送 Close 帧）。
    transport = e.transport
    if transport is not None:
        transport.abort()
    emit("E_disconnected")
    await asyncio.sleep(1)
    l2("after_E_gone")

    s2 = await connect()
    await send_c2c(s2, "S2_first_c2c_after_E_gone")
    l2("after_S2_first_c2c")
    await drain(s, 2, "S_after_S2_attach")
    for ws in (s, s2):
        try:
            await ws.close()
        except Exception:  # noqa: BLE001
            pass
    emit("diag_complete")


def main():
    asyncio.run(run())


if __name__ == "__main__":
    main()
