#!/usr/bin/env python3
"""pg30 租约墙压缩时间诊断（仅隔离验收栈）。

目的：用压缩 TTL（运行时 application:set_env，不改系统时钟）在几分钟内回答
  Q1 同一 token 的新连接是否复用旧连接签发的 C2C 租约（L2 节点级缓存，Sid=sha256(token)）；
     A 以 journal_c2c_lease 预热帧保证 T0 处是按被测 TTL 新签的租约（否则复用残留租约会让各腿测不到墙）；
  Q2 停库时，连接自身的会话租约仍有效，C2C 是否已因复用的旧租约过期而被拒；
  Q3 被拒帧的 status/reason/retryable，以及会话租约到期时的关闭码。

本脚本只做机制诊断，不能替代真实 1800s 停库证据（场景 A）。
用法: python3 lease_wall_diag.py <out_dir> [ttl_seconds=120]
      python3 lease_wall_diag.py <out_dir> seed       # 只为场景 A 预置一个「陈旧」C2C 每 peer 租约
      python3 lease_wall_diag.py <out_dir> g11 [ttl]  # 无心跳 socket：会话租约过期被拒 → PG 恢复后首发即续签
环境: ACC_DIR, WS_URL, PG_CONTAINER_ID, ACC_NODE, ACC_COOKIE, PG30_RPC
"""
import asyncio
import datetime
import json
import os
import re
import subprocess
import sys
import time
import urllib.request

import websockets

ACC = os.environ.get("ACC_DIR", "/private/tmp/imboy-rel30-acc")
WS = os.environ.get("WS_URL", "ws://127.0.0.1:19381/api/v1/ws")
PG_ID = os.environ["PG_CONTAINER_ID"]
PG_USER = os.environ.get("PG_USER", "imboy_user")
PG_DB = os.environ.get("PG_DB", "imboy_v1")
HTTP = os.environ.get("HTTP_URL", "http://127.0.0.1:19381")
NODE = os.environ.get("ACC_NODE", "imboy-acc@127.0.0.1")
COOKIE = os.environ["ACC_COOKIE"]
RPC = os.environ.get("PG30_RPC", os.path.join(os.path.dirname(os.path.abspath(__file__)), "lease_wall_rpc.escript"))
ACTOR, PEER = "81001", "81002"
ACTOR_DID = "88011"

OUT = sys.argv[1]
ARGS = sys.argv[2:]
if ARGS[:1] == ["seed"]:
    MODE, TTL = "seed", 0
elif ARGS[:1] == ["g11"]:
    MODE, TTL = "g11", (int(ARGS[1]) if len(ARGS) > 1 else 120)
else:
    MODE, TTL = "compressed", (int(ARGS[0]) if ARGS else 120)
os.makedirs(OUT, exist_ok=True)
GID = open(f"{ACC}/test_gid").read().strip()
SEQ = [0]
T0 = [None]
ORIGINAL_TTL = [None]


def now():
    return datetime.datetime.now(datetime.timezone.utc)


def emit(event, **kw):
    rel = None if T0[0] is None else round((time.monotonic() - T0[0]) * 1000)
    rec = {"ts": now().isoformat(timespec="milliseconds").replace("+00:00", "Z"),
           "t_ms": rel, "event": event, **kw}
    line = json.dumps(rec, ensure_ascii=False)
    print(line, flush=True)
    with open(os.path.join(OUT, "diag.jsonl"), "a", encoding="utf-8") as fh:
        fh.write(line + "\n")


def rpc(*args):
    proc = subprocess.run(["escript", RPC, NODE, COOKIE, *args],
                          capture_output=True, text=True, timeout=90)
    lines = [ln for ln in proc.stdout.splitlines() if ln.strip() and not ln.startswith("%")]
    return proc.returncode, (lines[-1] if lines else "")


def mid(kind):
    SEQ[0] += 1
    return f"pg30lw-{kind}-{SEQ[0]}-{int(time.time() * 1000)}"


def summary(raw, frame):
    if frame is None:
        return raw if isinstance(raw, str) and len(raw) < 120 else str(type(raw))
    out = dict(frame)
    payload = out.get("payload")
    if isinstance(payload, dict) and "content" in payload:
        payload = dict(payload, content=str(payload["content"])[:40])
    out["payload"] = payload
    return out


async def connect(role, did):
    with open(f"{ACC}/{role}.token", encoding="utf-8") as fh:
        token = fh.read().strip()
    headers = {"authorization": f"Bearer {token}", "did": did, "cos": "mac", "vsn": "1.0.0"}
    ws = await websockets.connect(WS, additional_headers=headers,
                                  subprotocols=["imboy-json", "text"],
                                  ping_interval=10, ping_timeout=20, max_size=10 * 1024 * 1024)
    emit("connected", role=role, did=did)
    return ws


async def recv_until(ws, pred, timeout, tag):
    deadline = time.monotonic() + timeout
    while True:
        left = deadline - time.monotonic()
        if left <= 0:
            raise TimeoutError(tag)
        raw = await asyncio.wait_for(ws.recv(), timeout=left)
        frame = None
        if isinstance(raw, str) and raw[:1] == "{":
            try:
                frame = json.loads(raw)
            except ValueError:
                frame = None
        emit("recv", tag=tag, frame=summary(raw, frame) if frame is not None else raw)
        if frame is not None and pred(frame):
            return frame


async def request(ws, frame, want_types, timeout=15):
    """发送一帧并等待其关联应答（in_reply_to 或 id）。返回 (应答帧, 毫秒)。

    被拒应答统一以 type=S2C 返回（action=service_unavailable 等），故文本帧的
    应答类型是 (C2C_SERVER_ACK, S2C) 两种。
    """
    if isinstance(want_types, str):
        want_types = (want_types,)
    rid = frame["id"]
    started = time.monotonic()
    await ws.send(json.dumps(frame, ensure_ascii=False))
    emit("send", id=rid, type=frame["type"], action=frame.get("action"), to=frame.get("to"))
    reply = await recv_until(
        ws, lambda f: f.get("type") in want_types and rid in (f.get("in_reply_to"), f.get("id")),
        timeout, rid)
    return reply, round((time.monotonic() - started) * 1000)


def text_frame(kind, to):
    return {"id": mid(kind.lower()), "type": kind, "from": ACTOR, "to": to, "msg_type": "text",
            "created_at": int(time.time() * 1000),
            "payload": {"content": f"pg30 lease-wall diag {kind} {SEQ[0]}"}}


def prep_frame(peer):
    """journal_c2c_lease 预热帧：服务端无条件按当前 TTL 重签（与 ws_load/Flutter 一致），
    保证 T0 处的租约寿命就是被测 TTL，而不是复用此前实验残留的 1800s 租约。"""
    return {"id": mid("prep"), "type": "C2C", "from": ACTOR, "to": peer, "msg_type": "text",
            "action": "journal_c2c_lease", "created_at": int(time.time() * 1000), "payload": {}}


def l2_lifetime(text):
    match = re.search(r"lifetime_s=([0-9.]+)", text)
    return float(match.group(1)) if match else None


def require_fresh_lease(text, ttl):
    """前置条件：L2 中必须是按当前 TTL 新签的租约；否则后续各腿测的不是墙。"""
    lifetime = l2_lifetime(text)
    if lifetime is None or abs(lifetime - ttl) > 1:
        emit("precondition_failed", reason="L2 lease is not freshly issued with the diagnostic TTL",
             l2=text, expected_lifetime_s=ttl)
        raise ValueError("lease precondition")


def delete_frame(action, to, target):
    return {"type": "S2C", "id": mid("del"), "action": action, **{"from": ACTOR, "to": to},
            "payload": {"old_msg_id": target}}


def outcome(reply):
    keys = ("type", "action", "status", "reason", "retryable", "journal_event_id", "partition_key",
            "s2c_seq", "target_msg_id")
    return {k: reply[k] for k in keys if k in reply}


async def wait_until(offset_ms, what):
    left = T0[0] + offset_ms / 1000 - time.monotonic()
    emit("wait", until_ms=offset_ms, purpose=what, sleep_s=round(max(left, 0), 1))
    await asyncio.sleep(max(left, 0))


def docker(*args, timeout=120):
    proc = subprocess.run(["docker", *args], capture_output=True, text=True, timeout=timeout)
    return proc.returncode, (proc.stdout + proc.stderr).strip()[-200:]


def pg_running():
    code, out = docker("inspect", "--format", "{{.State.Running}}", PG_ID)
    return out == "true"


def wait_backend_ok(limit=240):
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
    emit("start", ttl_seconds=TTL, mode="compressed_ttl_diagnostic", pg_container=PG_ID)
    env_before = rpc("env")[1]
    emit("rpc_env", result=env_before)
    ORIGINAL_TTL[0] = None if "undefined" in env_before else int(env_before.rstrip().rsplit("=", 1)[1])
    emit("rpc_mem", result=rpc("mem")[1])
    code, out = rpc("set_ttl", str(TTL))
    emit("rpc_set_ttl", rc=code, result=out)

    # Phase A：A 连接后先发预热帧（此刻按当前 TTL 签发 C2C 租约），再留 C2C/C2G 删除夹具。
    T0[0] = time.monotonic()
    a = await connect("alice1", ACTOR_DID)
    reply, ms = await request(a, prep_frame(PEER), ("C2C_SERVER_ACK", "S2C"))
    emit("phase_a_prep", t_ms=round((time.monotonic() - T0[0]) * 1000), latency_ms=ms, **outcome(reply))
    _, l2_prep = rpc("l2", f"{ACC}/alice1.token", PEER)
    emit("phase_a_l2_after_prep", t_ms=round((time.monotonic() - T0[0]) * 1000), result=l2_prep)
    require_fresh_lease(l2_prep, TTL)
    reply, ms = await request(a, text_frame("C2C", PEER), ("C2C_SERVER_ACK", "S2C"))
    emit("phase_a_c2c_text", t_ms=round((time.monotonic() - T0[0]) * 1000), latency_ms=ms, **outcome(reply))
    reply, ms = await request(a, text_frame("C2C", PEER), ("C2C_SERVER_ACK", "S2C"))
    c2c_target = reply.get("target_msg_id") or reply.get("id")
    emit("phase_a_c2c_target", latency_ms=ms, target=c2c_target, **outcome(reply))
    reply, ms = await request(a, text_frame("C2G", GID), ("C2G_SERVER_ACK", "S2C"))
    c2g_target = reply.get("id")
    emit("phase_a_c2g_target", latency_ms=ms, target=c2g_target, **outcome(reply))
    _, l2_a = rpc("l2", f"{ACC}/alice1.token", PEER)
    emit("phase_a_l2", t_ms=round((time.monotonic() - T0[0]) * 1000), result=l2_a)
    await a.close()
    emit("phase_a_closed", t_ms=round((time.monotonic() - T0[0]) * 1000))

    # Phase B：同一 token 的新连接 B；其首发 C2C 是否复用 A 的租约。
    await wait_until(TTL * 1000 // 3, "B attach")
    b = await connect("alice1", ACTOR_DID)
    attach_b_ms = round((time.monotonic() - T0[0]) * 1000)
    reply, ms = await request(b, text_frame("C2C", PEER), ("C2C_SERVER_ACK", "S2C"))
    _, l2_b = rpc("l2", f"{ACC}/alice1.token", PEER)
    emit("phase_b_first_c2c", attach_ms=attach_b_ms, t_ms=round((time.monotonic() - T0[0]) * 1000),
         latency_ms=ms, l2=l2_b, **outcome(reply))

    # Phase C：停库。
    await wait_until(TTL * 1000 // 3 + 10000, "PG stop")
    code, out = docker("stop", "--time", "15", PG_ID)
    emit("pg_stopped", rc=code, running=pg_running(), t_ms=round((time.monotonic() - T0[0]) * 1000), out=out)

    # Phase D：旧 C2C 租约已过期（T0+TTL），B 自身会话租约仍有效（attach_b+TTL）。
    await wait_until(TTL * 1000 + 10000, "outage legs")
    reply, ms = await request(b, text_frame("C2C", PEER), ("C2C_SERVER_ACK", "S2C"), timeout=20)
    emit("phase_d_c2c_text", latency_ms=ms, **outcome(reply))
    reply, ms = await request(b, delete_frame("C2C_DEL_EVERYONE", PEER, c2c_target), "S2C", timeout=20)
    emit("phase_d_c2c_delete", latency_ms=ms, **outcome(reply))
    reply, ms = await request(b, delete_frame("C2G_DEL_EVERYONE", GID, c2g_target), "S2C", timeout=20)
    emit("phase_d_c2g_delete", latency_ms=ms, **outcome(reply))
    emit("phase_d_done", t_ms=round((time.monotonic() - T0[0]) * 1000), attach_b_ms=attach_b_ms,
         session_wall_expected_ms=attach_b_ms + TTL * 1000)

    # Phase E：B 的会话租约到期后，应用层心跳应得到关闭帧。
    await wait_until(attach_b_ms + TTL * 1000 + 8000, "session wall")
    try:
        await b.send("ping")
        emit("send", id="ping")
        while True:
            raw = await asyncio.wait_for(b.recv(), timeout=15)
            emit("recv", tag="ping", frame=raw if isinstance(raw, str) and len(raw) < 200 else "?")
    except websockets.exceptions.ConnectionClosed as err:
        emit("phase_e_closed", code=getattr(err.rcvd, "code", None) if err.rcvd else None,
             reason=getattr(err.rcvd, "reason", None) if err.rcvd else None, error=type(err).__name__)
    except (TimeoutError, asyncio.TimeoutError) as err:
        emit("phase_e_timeout", error=type(err).__name__)
    try:
        await b.close()
    except Exception:  # noqa: BLE001
        pass

    # Phase F：恢复 PG；同 token 新连接的 C2C 应惰性重签自愈。
    if not pg_running():
        code, out = docker("start", PG_ID)
        emit("pg_started", rc=code, running=pg_running(), out=out)
    emit("backend_ready", ok=await asyncio.to_thread(wait_backend_ok))
    c = await connect("alice1", ACTOR_DID)
    reply, ms = await request(c, text_frame("C2C", PEER), ("C2C_SERVER_ACK", "S2C"))
    _, l2_c = rpc("l2", f"{ACC}/alice1.token", PEER)
    emit("phase_f_c2c_after_recovery", latency_ms=ms, l2=l2_c, **outcome(reply))
    await c.close()


async def seed():
    """只签发并登记一个 C2C 每 peer 租约，供场景 A 预置「陈旧」租约；不停库、不改 TTL。

    引擎 alice（alice1.token / did 88011）的 C2C 动作按 (sha256(token), peer) 复用 L2
    缓存里仍有效的租约。run_window_a.sh seed 在停库前约 10 分钟调用本模式：这里签发
    的租约，其墙 = 签发时刻 + TTL，就确定地落在停库窗口内（第二波之后、第三波之前）。
    """
    emit("start", mode="seed_stale_c2c_lease", pg_container=PG_ID)
    emit("rpc_env", result=rpc("env")[1])
    emit("seed_l2_before", result=rpc("l2", f"{ACC}/alice1.token", PEER)[1])
    a = await connect("alice1", ACTOR_DID)
    reply, ms = await request(a, prep_frame(PEER), ("C2C_SERVER_ACK", "S2C"))
    emit("seed_prep", latency_ms=ms, **outcome(reply))
    emit("seed_l2_after", result=rpc("l2", f"{ACC}/alice1.token", PEER)[1])
    await a.close()


def pg_ready(limit=120):
    """PG 容器内 pg_isready（恢复点；readyz 在 cache_sync 回收期会如实 503，不作恢复判据）。"""
    deadline = time.monotonic() + limit
    while time.monotonic() < deadline:
        if docker("exec", PG_ID, "pg_isready", "-U", PG_USER, "-d", PG_DB)[0] == 0:
            return True
        time.sleep(1)
    return False


async def g11():
    """无心跳 socket 的恢复不对称（G11）。

    该 socket 全程不发应用层心跳：会话租约只在 attach 时签发一次。停库并越过租约墙后，
    C2G 发送与 C2G 删除被拒；PG 恢复后在同一 socket 上直接再发（仍不发心跳）——发送侧
    惰性续签生效时，首个 C2G 发送/删除即被受理。接收侧不在本腿范围（它仍等心跳）。
    """
    emit("start", mode="g11_no_heartbeat_send_renewal", ttl_seconds=TTL, pg_container=PG_ID)
    env_before = rpc("env")[1]
    ORIGINAL_TTL[0] = None if "undefined" in env_before else int(env_before.rstrip().rsplit("=", 1)[1])
    emit("rpc_set_ttl", result=rpc("set_ttl", str(TTL))[1])
    T0[0] = time.monotonic()
    a = await connect("alice1", ACTOR_DID)
    attach_ms = round((time.monotonic() - T0[0]) * 1000)
    reply, ms = await request(a, text_frame("C2G", GID), ("C2G_SERVER_ACK", "S2C"))
    c2g_target = reply.get("id")
    emit("g11_baseline_c2g", attach_ms=attach_ms, latency_ms=ms, target=c2g_target, **outcome(reply))
    await wait_until(attach_ms + TTL * 1000 // 3, "PG stop")
    code, out = docker("stop", "--time", "15", PG_ID)
    emit("pg_stopped", rc=code, running=pg_running(), out=out)
    await wait_until(attach_ms + TTL * 1000 + 8000, "session wall")
    reply, ms = await request(a, text_frame("C2G", GID), ("C2G_SERVER_ACK", "S2C"), timeout=20)
    emit("g11_c2g_after_wall_pg_down", latency_ms=ms, **outcome(reply))
    reply, ms = await request(a, delete_frame("C2G_DEL_EVERYONE", GID, c2g_target), "S2C", timeout=20)
    emit("g11_c2g_delete_after_wall_pg_down", latency_ms=ms, **outcome(reply))
    code, out = docker("start", PG_ID)
    emit("pg_started", rc=code, running=pg_running(), out=out)
    ready = await asyncio.to_thread(pg_ready)
    emit("pg_ready", ok=ready, since_start_s=round(time.monotonic() - T0[0], 1))
    # 同一 socket、零心跳：发送侧应自行从 PG 事实续签。
    reply, ms = await request(a, text_frame("C2G", GID), ("C2G_SERVER_ACK", "S2C"), timeout=20)
    emit("g11_c2g_after_recovery_no_heartbeat", latency_ms=ms, **outcome(reply))
    reply, ms = await request(a, delete_frame("C2G_DEL_EVERYONE", GID, c2g_target), "S2C", timeout=20)
    emit("g11_c2g_delete_after_recovery_no_heartbeat", latency_ms=ms, **outcome(reply))
    await a.close()


def main():
    try:
        asyncio.run({"seed": seed, "g11": g11}.get(MODE, run)())
        emit("diag_complete")
    finally:
        if not pg_running():
            emit("restore_pg_start", result=docker("start", PG_ID))
        if MODE == "seed":
            emit("restore_ttl", result="untouched (seed mode)")
        elif ORIGINAL_TTL[0] is None:
            emit("restore_ttl", result=rpc("unset_ttl")[1])
        else:
            emit("restore_ttl", result=rpc("set_ttl", str(ORIGINAL_TTL[0]))[1])
        emit("restore_env", result=rpc("env")[1])


if __name__ == "__main__":
    main()
