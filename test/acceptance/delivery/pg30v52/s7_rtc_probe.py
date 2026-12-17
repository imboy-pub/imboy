#!/usr/bin/env python3
"""S7 RTC probe on the lane stack: L1 signaling + established-call outage signaling.

Covers:
  L1: offer/answer/candidate bidirectional with WEBRTC_SERVER_ACK + peer delivery
      (implicitly exercises RTC call-lease issuance; default policy, standard TTL).
  L2: established call candidate during a short PG outage, new-call offer rejected
      fail-closed during outage, recovery readyz + new-call establishment.

Only synthetic SDP/candidate strings and lane tokens (read from 0600 file, never
printed) are used. Stops/starts only the explicitly confirmed lane PG container ID.
"""
from __future__ import annotations

import argparse
import asyncio
import base64
import hashlib
import hmac
import http.client
import json
import subprocess
import sys
import time
import uuid
from datetime import datetime, timezone
from pathlib import Path

from websockets.asyncio.client import connect


def utc_now():
    return datetime.now(timezone.utc).isoformat(timespec="milliseconds").replace("+00:00", "Z")


def now_ms():
    return int(time.time() * 1000)


class Client:
    def __init__(self, name, info, ws_url, raw_fh):
        self.name, self.info = name, info
        self.ws_url = ws_url
        self.raw_fh = raw_fh
        self.frames = []  # (ms, frame)
        self.ws = None
        self.task = None

    async def connect(self):
        self.ws = await connect(
            self.ws_url, subprotocols=["imboy-json"], open_timeout=10,
            additional_headers={"authorization": f"Bearer {self.info['token']}",
                                "did": self.info["did"], "cos": "mac", "vsn": "1.0.0"},
            ping_interval=None,
        )
        self.task = asyncio.create_task(self._reader())

    async def _reader(self):
        try:
            async for raw in self.ws:
                if isinstance(raw, str) and raw in ("pong", "PONG"):
                    continue
                try:
                    f = json.loads(raw)
                except Exception:
                    f = {"raw": str(raw)[:200]}
                t = now_ms()
                self.frames.append((t, f))
                self.raw_fh.write(json.dumps({"ts_utc": utc_now(), "who": self.name,
                                              "dir": "recv", "frame": f}, ensure_ascii=False) + "\n")
                self.raw_fh.flush()
        except Exception:
            pass

    async def send(self, frame):
        t = now_ms()
        await self.ws.send(json.dumps(frame))
        self.raw_fh.write(json.dumps({"ts_utc": utc_now(), "who": self.name,
                                      "dir": "send", "frame": frame}, ensure_ascii=False) + "\n")
        self.raw_fh.flush()
        return t

    def find(self, pred):
        return [(t, f) for (t, f) in self.frames if pred(f)]

    async def close(self):
        if self.task:
            self.task.cancel()
        try:
            await self.ws.close()
        except Exception:
            pass


def is_ack(f, mid):
    return f.get("type") == "WEBRTC_SERVER_ACK" and (f.get("id") == mid or f.get("in_reply_to") == mid)


def is_delivery(f, dtype, call_id):
    return f.get("type") == dtype and (f.get("id") == call_id
                                       or (f.get("payload") or {}).get("call_id") == call_id)


def rtc_frame(mid, mtype, frm, to, call_id, sdp=None, candidate=None):
    payload = {"call_id": call_id}
    if sdp is not None:
        payload["sdp"] = sdp
    if candidate is not None:
        payload["candidate"] = candidate
    return {"id": mid, "type": mtype, "from": int(frm), "to": int(to),
            "ts": now_ms(), "created_at": now_ms(), "msg_type": "rtc", "payload": payload}


async def wait_for(pred, clients, timeout_s, since_ms=None):
    end = time.monotonic() + timeout_s
    while time.monotonic() < end:
        for c in clients:
            hits = [(t, f) for (t, f) in c.find(pred) if since_ms is None or t >= since_ms]
            if hits:
                return hits[0]
        await asyncio.sleep(0.05)
    return None


async def establish_call(a, b, call_id, timeout_s=12):
    mid = call_id
    steps = {}
    steps["t_offer_sent"] = await a.send(rtc_frame(mid, "webrtc_offer", a.info["uid"], b.info["uid"],
                                                    call_id, sdp="s7-sdp-" + call_id[:8]))
    ack = await wait_for(lambda f: is_ack(f, mid), [a], timeout_s, since_ms=steps["t_offer_sent"])
    steps["t_ack_a"] = ack[0] if ack else None
    deliv = await wait_for(lambda f: is_delivery(f, "WEBRTC_OFFER", call_id), [b], timeout_s, since_ms=steps["t_offer_sent"])
    steps["t_offer_at_b"] = deliv[0] if deliv else None
    if not (ack and deliv):
        return steps, False
    steps["t_answer_sent"] = await b.send(rtc_frame(mid, "webrtc_answer", b.info["uid"], a.info["uid"],
                                                     call_id, sdp="s7-answer-" + call_id[:8]))
    ack2 = await wait_for(lambda f: is_ack(f, mid), [b], timeout_s, since_ms=steps["t_answer_sent"])
    steps["t_ack_b"] = ack2[0] if ack2 else None
    deliv2 = await wait_for(lambda f: is_delivery(f, "WEBRTC_ANSWER", call_id), [a], timeout_s, since_ms=steps["t_answer_sent"])
    steps["t_answer_at_a"] = deliv2[0] if deliv2 else None
    ok = all(steps.get(k) for k in ("t_ack_a", "t_offer_at_b", "t_ack_b", "t_answer_at_a"))
    return steps, ok


async def send_candidate(sender, peer, call_id, cand, timeout_s=12):
    mid = call_id
    t_sent = await sender.send(rtc_frame(mid, "webrtc_candidate", sender.info["uid"], peer.info["uid"],
                                         call_id, candidate=cand))
    ack = await wait_for(lambda f: is_ack(f, mid), [sender], timeout_s, since_ms=t_sent)
    deliv = await wait_for(lambda f: is_delivery(f, "WEBRTC_CANDIDATE", call_id)
                           and (f.get("payload") or {}).get("candidate") == cand, [peer], timeout_s, since_ms=t_sent)
    return {"t_sent": t_sent, "t_ack": ack[0] if ack else None,
            "t_delivered": deliv[0] if deliv else None}


def http_readyz(base, timeout=3):
    from urllib.parse import urlsplit
    u = urlsplit(base)
    try:
        conn = http.client.HTTPConnection(u.hostname, u.port, timeout=timeout)
        conn.request("GET", "/readyz")
        r = conn.getresponse()
        body = r.read()
        conn.close()
        return r.status == 200
    except Exception:
        return False


def pg_ready(args):
    try:
        import psycopg
        pw = Path(args.pg_password_file).read_text(encoding="utf-8").strip()
        with psycopg.connect(host=args.pg_host, port=args.pg_port, user=args.pg_user,
                             dbname=args.pg_db, password=pw, connect_timeout=1) as c:
            c.execute("select 1")
        return True
    except Exception:
        return False


async def main_async(args):
    tokens = json.loads(Path(args.tokens_file).read_text())
    alice, bob = tokens["alice"], tokens["bob"]
    out_path = Path(args.out)
    out_path.parent.mkdir(parents=True, exist_ok=True)
    raw_fh = open(out_path.with_suffix(".frames.jsonl"), "a", encoding="utf-8")
    summary = {}
    checks = {}

    def emit(event, **kw):
        rec = {"event": event, "ts_utc": utc_now(), "ts_epoch": time.time(), **kw}
        print(json.dumps(rec, ensure_ascii=False), flush=True)
        with open(out_path, "a", encoding="utf-8") as fh:
            fh.write(json.dumps(rec, ensure_ascii=False) + "\n")

    info = subprocess.run(["docker", "inspect", "--type", "container", args.pg_container],
                          check=True, capture_output=True, text=True, timeout=20).stdout
    cdata = json.loads(info)[0]
    cid = cdata["Id"]
    if args.pg_container_id and cid != args.pg_container_id:
        emit("probe_failed", reason="pg_container_id_mismatch")
        return 2
    policy = (cdata.get("HostConfig", {}).get("RestartPolicy") or {}).get("Name", "")
    if policy not in ("", "no"):
        emit("probe_failed", reason=f"restart_policy={policy}")
        return 2

    a, b = Client("alice", alice, args.ws_url, raw_fh), Client("bob", bob, args.ws_url, raw_fh)
    await a.connect()
    await b.connect()
    await asyncio.sleep(0.4)

    # ---- L1
    call1 = "s7callL1-" + uuid.uuid4().hex[:8]
    steps1, ok1 = await establish_call(a, b, call1, 15)
    emit("l1_establish", call=call1, ok=ok1, steps=steps1,
         offer_ms=(steps1.get("t_offer_at_b") - steps1["t_offer_sent"]) if steps1.get("t_offer_at_b") and steps1.get("t_offer_sent") else None,
         answer_ms=(steps1.get("t_answer_at_a") - steps1["t_answer_sent"]) if steps1.get("t_answer_at_a") and steps1.get("t_answer_sent") else None)
    ca1 = await send_candidate(a, b, call1, "s7-cand-a1", 12)
    cb1 = await send_candidate(b, a, call1, "s7-cand-b1", 12)
    ok_cand1 = bool(ca1["t_ack"] and ca1["t_delivered"] and cb1["t_ack"] and cb1["t_delivered"])
    emit("l1_candidates", call=call1, ok=ok_cand1, a=ca1, b=cb1)
    checks["L1_ESTABLISH"] = ok1
    checks["L1_CANDIDATES"] = ok_cand1

    # ---- L2 pre-establish
    call2 = "s7callL2-" + uuid.uuid4().hex[:8]
    steps2, ok_pre = await establish_call(a, b, call2, 15)
    emit("l2_pre_establish", call=call2, ok=ok_pre, steps=steps2)
    checks["L2_PRE_ESTABLISH"] = ok_pre

    # stop PG for ~12s
    t0 = time.time()
    emit("pg_stop_started", container_id=cid)
    subprocess.run(["docker", "stop", "--time", "3", cid], check=True,
                   stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL, timeout=30)
    deadline = time.monotonic() + 20
    while time.monotonic() < deadline and pg_ready(args):
        await asyncio.sleep(0.1)
    down_t = time.time()
    emit("pg_down", since_stop_s=round(down_t - t0, 2))

    # candidate on established call during outage
    cand = await send_candidate(a, b, call2, "s7-cand-outage", 15)
    ok_existing = bool(cand["t_ack"] and cand["t_delivered"])
    emit("l2_existing_call_candidate", call=call2, ok=ok_existing, **_minimal(cand, down_t))
    checks["L2_EXISTING_CALL_CANDIDATE"] = ok_existing

    # new-call offer during outage must be rejected fail-closed
    ncall = "s7callL2N-" + uuid.uuid4().hex[:8]
    t_sent = await a.send(rtc_frame(ncall, "webrtc_offer", alice["uid"], bob["uid"], ncall, sdp="s7-new-outage"))
    rej = await wait_for(lambda f: f.get("type") == "S2C" and f.get("action") == "service_unavailable",
                         [a], 15)
    npeer = b.find(lambda f: f.get("type") == "WEBRTC_OFFER"
                   and (f.get("id") == ncall or (f.get("payload") or {}).get("call_id") == ncall))
    ackn = a.find(lambda f: is_ack(f, ncall))
    ok_reject = bool(rej) and not npeer and not ackn
    emit("l2_new_offer_rejected", call=ncall, ok=ok_reject,
         action=rej[1].get("action") if rej else None,
         reject_ms=(rej[0] - t_sent) if rej else None,
         peer_delivered=len(npeer), unexpected_ack=bool(ackn))
    checks["L2_NEW_OFFER_REJECTED"] = ok_reject

    await asyncio.sleep(max(0.0, 11.0 - (time.time() - down_t)))
    emit("pg_start_started", container_id=cid)
    subprocess.run(["docker", "start", cid], check=True,
                   stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL, timeout=30)
    deadline = time.monotonic() + 90
    while time.monotonic() < deadline and not pg_ready(args):
        await asyncio.sleep(0.2)
    up_t = time.time()
    emit("pg_up", outage_measured_s=round(up_t - down_t, 2))
    ready_t0 = time.monotonic()
    ready_ms = None
    while time.monotonic() - ready_t0 < 90:
        if await asyncio.to_thread(http_readyz, args.http_base):
            ready_ms = round((time.monotonic() - ready_t0) * 1000, 1)
            break
        await asyncio.sleep(0.5)
    emit("readyz_recovered", recovered_ms=ready_ms)
    checks["L2_READYZ_RECOVERED"] = ready_ms is not None

    # recovery heartbeat + new call
    await a.ws.send("ping")
    await b.ws.send("ping")
    await asyncio.sleep(1.5)
    call3 = "s7callL2R-" + uuid.uuid4().hex[:8]
    steps3, ok_rec = await establish_call(a, b, call3, 18)
    emit("l2_recovery_new_call", call=call3, ok=ok_rec, steps=steps3)
    checks["L2_RECOVERY_NEW_CALL"] = ok_rec

    await a.close()
    await b.close()
    raw_fh.close()
    ok_all = all(checks.values())
    summary = {"checks": checks, "all_pass": ok_all, "outage_measured_s": round(up_t - down_t, 2)}
    emit("probe_done", ok=ok_all, **summary)
    out_path.write_text(json.dumps(summary, ensure_ascii=False, indent=2), encoding="utf-8")
    return 0 if ok_all else 1


def _minimal(cand, down_epoch):
    return {"t_sent": cand["t_sent"], "t_ack": cand["t_ack"], "t_delivered": cand["t_delivered"],
            "ack_since_down_s": round(cand["t_ack"] / 1000 - down_epoch, 2) if cand["t_ack"] else None,
            "delivered_since_down_s": round(cand["t_delivered"] / 1000 - down_epoch, 2) if cand["t_delivered"] else None}


def main():
    p = argparse.ArgumentParser()
    p.add_argument("--ws-url", default="ws://127.0.0.1:26825/api/v1/ws")
    p.add_argument("--http-base", default="http://127.0.0.1:26825")
    p.add_argument("--tokens-file", default="/private/tmp/pg30v52-a5/acc/session.json")
    p.add_argument("--out", required=True)
    p.add_argument("--pg-container", default="pg30v52-a5-pg18")
    p.add_argument("--pg-container-id", default=None)
    p.add_argument("--pg-host", default="127.0.0.1")
    p.add_argument("--pg-port", type=int, default=25825)
    p.add_argument("--pg-user", default="imboy_user")
    p.add_argument("--pg-db", default="imboy_v1")
    p.add_argument("--pg-password-file", default="/private/tmp/pg30v52-a5/acc/pg.pw")
    args = p.parse_args()
    sys.exit(asyncio.run(main_async(args)))


if __name__ == "__main__":
    main()
