#!/usr/bin/env python3
"""S7 F-4/F-5 probe: WAL wakeup for a Journal-lane group schedule reminder.

Creates a synthetic group schedule through the product HTTP API on the lane stack,
connects alice+bob over the JSON WS protocol, and observes whether the due
reminder produces a WAL-backed offline-pull notice / pull page row. Also records
the synthetic PG rows and projector checkpoint state. No secrets are printed.
"""
from __future__ import annotations

import argparse
import asyncio
import base64
import hashlib
import hmac
import http.client
import json
import sys
import time
from datetime import datetime, timezone
from pathlib import Path
from urllib.parse import urlsplit

from websockets.asyncio.client import connect


def utc_now():
    return datetime.now(timezone.utc).isoformat(timespec="milliseconds").replace("+00:00", "Z")


def sign_headers(tokens, sign_key_file, role):
    info = tokens[role]
    key = Path(sign_key_file).read_text(encoding="utf-8").strip().encode()
    did = info["did"]
    plain = f"{did}|1.0.0|mac|pub.imboy.apk".encode()
    sig = base64.b64encode(hmac.new(key, plain, hashlib.sha512).digest()).decode()
    return {
        "authorization": f"Bearer {info['token']}",
        "did": did, "cos": "mac", "vsn": "1.0.0",
        "pkg": "pub.imboy.apk", "sign": sig, "method": "sha512",
    }


def http_json(base, method, path, headers, body=None, timeout=10):
    u = urlsplit(base)
    conn = http.client.HTTPConnection(u.hostname, u.port, timeout=timeout)
    h = dict(headers)
    if body is not None:
        h["content-type"] = "application/json"
        conn.request(method, path, body=json.dumps(body), headers=h)
    else:
        conn.request(method, path, headers=h)
    resp = conn.getresponse()
    txt = resp.read().decode("utf-8", "replace")
    conn.close()
    try:
        return resp.status, json.loads(txt)
    except Exception:
        return resp.status, {"raw": txt[:300]}


class WSListener:
    def __init__(self, role, info, ws_url, out):
        self.role = role
        self.info = info
        self.ws_url = ws_url
        self.out = out
        self.frames = []
        self.ws = None
        self.task = None

    async def connect(self):
        self.ws = await connect(
            self.ws_url, subprotocols=["imboy-json"], open_timeout=8,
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
                self.frames.append((time.time(), f))
                self.out.write(json.dumps({"ts_utc": utc_now(), "role": self.role,
                                           "dir": "recv", "frame": f}, ensure_ascii=False) + "\n")
                self.out.flush()
        except Exception:
            pass

    async def close(self):
        if self.task:
            self.task.cancel()
        if self.ws:
            try:
                await self.ws.close()
            except Exception:
                pass


async def run(args):
    tokens = json.loads(Path(args.tokens_file).read_text())
    sign_kf = args.sign_key_file
    ha = sign_headers(tokens, sign_kf, "alice")
    hb = sign_headers(tokens, sign_kf, "bob")
    events = []
    out_path = Path(args.out)
    out_path.parent.mkdir(parents=True, exist_ok=True)
    raw_path = out_path.with_suffix(".frames.jsonl")
    raw_fh = open(raw_path, "a", encoding="utf-8")

    def emit(event, **fields):
        rec = {"event": event, "ts_utc": utc_now(), "ts_epoch": time.time(), **fields}
        events.append(rec)
        print(json.dumps(rec, ensure_ascii=False), flush=True)

    # group schedule create
    now_ms = int(time.time() * 1000)
    due_in = float(args.due_in_s)
    start_ms = now_ms + int((due_in + 60) * 1000)
    due_ms = start_ms - 60_000
    body = {
        "group_id": args.group_id, "title": f"a5-s7-remind-{int(time.time())}",
        "description": "s7 F-4/F-5 probe", "location": "",
        "start_at": start_ms, "end_at": start_ms + 1800_000,
        "remind_before": 1,
        "participant_ids": [int(tokens["alice"]["uid"]), int(tokens["bob"]["uid"])],
    }
    st, d = http_json(args.http_base, "POST", "/api/v1/group_schedule/create", ha, body)
    payload = d.get("payload") if isinstance(d, dict) else {}
    sid = payload.get("schedule_id") if isinstance(payload, dict) else None
    emit("schedule_create", http_status=st, code=d.get("code") if isinstance(d, dict) else None,
         schedule_id=sid,
         reminder_registration=payload.get("reminder_registration") if isinstance(payload, dict) else None,
         message_status=payload.get("message_status") if isinstance(payload, dict) else None,
         due_ms=due_ms, due_in_s=round((due_ms - int(time.time() * 1000)) / 1000, 2))
    if not sid:
        emit("probe_failed", reason="schedule_create_failed", response=str(d)[:400])
        raw_fh.close()
        out_path.write_text(json.dumps(events, ensure_ascii=False, indent=2))
        return 1

    alice = WSListener("alice", tokens["alice"], args.ws_url, raw_fh)
    bob = WSListener("bob", tokens["bob"], args.ws_url, raw_fh)
    await alice.connect()
    await bob.connect()
    emit("ws_connected", roles=["alice", "bob"], due_in_s=round((due_ms - int(time.time() * 1000)) / 1000, 2))

    # wait until due + a few seconds (bounded)
    wait_s = max(0.0, (due_ms - int(time.time() * 1000)) / 1000.0)
    await asyncio.sleep(wait_s + 0.5)
    emit("due_reached", since_due_s=round((int(time.time() * 1000) - due_ms) / 1000, 2))

    def offline_pull(headers, tag):
        st, d = http_json(args.http_base, "GET",
                          "/api/v1/msg/offline?limit=200&s2c_delete_cursor=wal:start", headers)
        p = d.get("payload") if isinstance(d, dict) else {}
        sd = (p or {}).get("s2c_delete") if isinstance(p, dict) else {}
        s2c = (p or {}).get("s2c") if isinstance(p, dict) else {}
        hits = []
        for key, sec in (("s2c_delete", sd), ("s2c", s2c)):
            if not isinstance(sec, dict):
                continue
            for row in sec.get("list") or []:
                action = row.get("action")
                if action == "schedule_remind" or "schedule_remind" in json.dumps(row, ensure_ascii=False):
                    hits.append({"section": key, "id": row.get("id"), "action": action,
                                 "payload_keys": sorted((row.get("payload") or {}).keys())
                                 if isinstance(row.get("payload"), dict) else None})
        emit("offline_pull", tag=tag, status=st, code=d.get("code") if isinstance(d, dict) else None,
             s2c_delete_total=(sd or {}).get("total") if isinstance(sd, dict) else None,
             s2c_total=(s2c or {}).get("total") if isinstance(s2c, dict) else None,
             schedule_remind_hits=len(hits), hits=hits[:3],
             unavailable=(p or {}).get("unavailable_types") if isinstance(p, dict) else None)
        return hits

    deadline = time.time() + args.observe_timeout_s
    observed_hits = []
    any_pull_notice = False
    first_notice_epoch = None
    while time.time() < deadline:
        # check WS frames for pull_offline_msg or schedule_remind
        for role, listener in (("alice", alice), ("bob", bob)):
            for t, f in listener.frames:
                hit = (f.get("action") == "pull_offline_msg" or f.get("type") == "pull_offline_msg"
                       or "schedule_remind" in json.dumps(f, ensure_ascii=False))
                if hit:
                    any_pull_notice = True
                    if first_notice_epoch is None or t < first_notice_epoch:
                        first_notice_epoch = t
        if any_pull_notice:
            break
        await asyncio.sleep(0.25)
    if first_notice_epoch is not None:
        emit("ws_wake_observed", due_to_notice_ms=round((first_notice_epoch * 1000) - due_ms, 1),
             since_due_s=round(first_notice_epoch - due_ms / 1000.0, 2))
    hits_a = offline_pull(ha, "after_due_alice")
    hits_b = offline_pull(hb, "after_due_bob")
    observed_hits = hits_a or hits_b

    # let projection settle, then inspect PG rows
    await asyncio.sleep(2.0)
    pg_result = {}
    try:
        import psycopg
        pw = Path(args.pg_password_file).read_text(encoding="utf-8").strip()
        with psycopg.connect(host=args.pg_host, port=args.pg_port, user=args.pg_user,
                             dbname=args.pg_db, password=pw, connect_timeout=3) as conn:
            rows = conn.execute(
                "SELECT user_id, is_sent, journal_reserved_at IS NOT NULL, journal_registered_at IS NOT NULL "
                "FROM public.group_schedule_remind WHERE schedule_id=%s ORDER BY user_id", (sid,)).fetchall()
            pg_result["remind_rows"] = [
                {"user_id": r[0], "is_sent": r[1], "journal_reserved": r[2], "journal_registered": r[3]}
                for r in rows]
            s2c_rows = conn.execute(
                "SELECT count(*) FROM public.msg_s2c WHERE payload::text LIKE %s",
                (f"%{sid}%",)).fetchone()[0]
            pg_result["msg_s2c_rows_matching_schedule"] = s2c_rows
            cps = conn.execute(
                "SELECT partition_key, last_partition_seq FROM public.msg_journal_projector_checkpoint "
                "WHERE partition_key LIKE 's2cnotice:%' ORDER BY partition_key").fetchall()
            pg_result["s2cnotice_checkpoints"] = {r[0]: r[1] for r in cps}
    except Exception as exc:
        pg_result["error"] = f"{type(exc).__name__}:{exc}"

    ws_frames = []
    for role, listener in (("alice", alice), ("bob", bob)):
        for t, f in listener.frames:
            if f.get("action") == "pull_offline_msg" or "schedule_remind" in json.dumps(f, ensure_ascii=False):
                ws_frames.append({"role": role, "action": f.get("action"), "type": f.get("type")})
    emit("observation_summary", pull_offline_notice=any_pull_notice,
         schedule_remind_offline_hits=len(observed_hits),
         ws_schedule_frames=len(ws_frames), pg=pg_result)
    await alice.close()
    await bob.close()
    raw_fh.close()
    out_path.write_text(json.dumps(events, ensure_ascii=False, indent=2), encoding="utf-8")

    ok = bool(observed_hits or any_pull_notice)
    emit("probe_done", ok=ok)
    print(json.dumps({"ok": ok, "schedule_id": sid, "pull_offline_notice": any_pull_notice,
                      "offline_hits": len(observed_hits), "pg": pg_result}, ensure_ascii=False))
    return 0 if ok else 1


def main():
    p = argparse.ArgumentParser()
    p.add_argument("--ws-url", default="ws://127.0.0.1:26825/api/v1/ws")
    p.add_argument("--http-base", default="http://127.0.0.1:26825")
    p.add_argument("--tokens-file", default="/private/tmp/pg30v52-a5/acc/session.json")
    p.add_argument("--sign-key-file", default="/private/tmp/pg30v52-a5/acc/sign.key")
    p.add_argument("--group-id", default="900500000001")
    p.add_argument("--due-in-s", type=float, default=15.0)
    p.add_argument("--observe-timeout-s", type=float, default=20.0)
    p.add_argument("--out", required=True)
    p.add_argument("--pg-host", default="127.0.0.1")
    p.add_argument("--pg-port", type=int, default=25825)
    p.add_argument("--pg-user", default="imboy_user")
    p.add_argument("--pg-db", default="imboy_v1")
    p.add_argument("--pg-password-file", default="/private/tmp/pg30v52-a5/acc/pg.pw")
    args = p.parse_args()
    sys.exit(asyncio.run(run(args)))


if __name__ == "__main__":
    main()
