#!/usr/bin/env python3
"""S7 L/M rebuilt probe: C2C message sent before Journal node rekey, read back after.

Two phases driven around the product rekey tool (scripts/release/journal_node_rekey.escript):
  pre  : connect alice/bob, preheat C2C peer lease, send a marked C2C message,
         verify C2C_SERVER_ACK + online delivery + CLIENT_ACK_CONFIRM, persist state.
  post : after node identity was rekeyed/restarted, reconnect, read the pre-rekey
         message back through bob's offline pull (WAL-backed) and send a new
         post-rekey message; verify ACK/delivery/CLIENT_ACK and PG projection rows.

No secrets are printed; tokens/sign key are read from 0600 files.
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
import uuid
from datetime import datetime, timezone
from pathlib import Path
from urllib.parse import urlencode

from websockets.asyncio.client import connect


def utc_now():
    return datetime.now(timezone.utc).isoformat(timespec="milliseconds").replace("+00:00", "Z")


def now_ms():
    return int(time.time() * 1000)


class Client:
    def __init__(self, name, info, ws_url, raw_fh):
        self.name, self.info, self.ws_url, self.raw_fh = name, info, ws_url, raw_fh
        self.frames = []
        self.ws = None
        self.task = None

    def headers(self):
        return {"authorization": f"Bearer {self.info['token']}", "did": self.info["did"],
                "cos": "mac", "vsn": "1.0.0"}

    async def connect(self):
        self.ws = await connect(self.ws_url, subprotocols=["imboy-json"], open_timeout=10,
                                additional_headers=self.headers(), ping_interval=None)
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
                self.frames.append((now_ms(), f))
                self.raw_fh.write(json.dumps({"ts_utc": utc_now(), "who": self.name,
                                              "dir": "recv", "frame": f}, ensure_ascii=False) + "\n")
                self.raw_fh.flush()
        except Exception:
            pass

    async def send(self, frame, raw=False):
        t = now_ms()
        await self.ws.send(frame if raw else json.dumps(frame))
        self.raw_fh.write(json.dumps({"ts_utc": utc_now(), "who": self.name,
                                      "dir": "send", "frame": frame}, ensure_ascii=False) + "\n")
        self.raw_fh.flush()
        return t

    def mark(self):
        return len(self.frames)

    def find(self, pred, start=0):
        return [(t, f) for (t, f) in self.frames[start:] if pred(f)]

    async def wait_for(self, pred, timeout, start=0):
        end = time.monotonic() + timeout
        while time.monotonic() < end:
            hits = self.find(pred, start)
            if hits:
                return hits[0]
            await asyncio.sleep(0.05)
        return None

    async def close(self):
        if self.task:
            self.task.cancel()
        try:
            await self.ws.close()
        except Exception:
            pass


async def send_c2c(sender, recipient, client_sender, client_recipient, mid, content, timeout=10):
    s_mark = sender.mark()
    r_mark = recipient.mark()
    frame = {"id": mid, "type": "C2C", "from": str(sender.info["uid"]), "to": str(recipient.info["uid"]),
             "msg_type": "text", "created_at": now_ms(), "payload": {"content": content}}
    t_sent = await sender.send(frame)
    ack_tf = await sender.wait_for(
        lambda f: (f.get("id") == mid or f.get("in_reply_to") == mid)
        and f.get("type") != "C2C", timeout, start=s_mark)
    ack = ack_tf[1] if ack_tf else None
    accepted = (isinstance(ack, dict) and ack.get("type") == "C2C_SERVER_ACK"
                and ack.get("in_reply_to") == mid and isinstance(ack.get("conv_seq"), int))
    out = {"sent_ms": t_sent, "ack": ack, "accepted": accepted,
           "conv_seq": ack.get("conv_seq") if accepted else None}
    if accepted:
        deliv_tf = await recipient.wait_for(lambda f: f.get("id") == mid and f.get("type") == "C2C",
                                            timeout, start=r_mark)
        out["delivered"] = bool(deliv_tf)
        out["delivered_ms"] = deliv_tf[0] if deliv_tf else None
        if deliv_tf:
            c_mark = recipient.mark()
            await recipient.send(f"CLIENT_ACK,C2C,{mid},{recipient.info['did']}", raw=True)
            conf_tf = await recipient.wait_for(
                lambda f: (f.get("type") == "CLIENT_ACK_CONFIRM" or f.get("action") == "CLIENT_ACK_CONFIRM")
                and f.get("id") == mid, timeout, start=c_mark)
            out["client_ack_confirm"] = bool(conf_tf)
    return out


def offline_get(base, info, did, params):
    from urllib.parse import urlsplit
    u = urlsplit(base)
    conn = http.client.HTTPConnection(u.hostname, u.port, timeout=10)
    h = {"authorization": f"Bearer {info['token']}", "did": did, "cos": "mac", "vsn": "1.0.0"}
    conn.request("GET", "/api/v1/msg/offline?" + urlencode(params), headers=h)
    resp = conn.getresponse()
    data = json.loads(resp.read().decode())
    conn.close()
    return resp.status, data


async def phase_pre(args):
    tokens = json.loads(Path(args.tokens_file).read_text())
    out_path = Path(args.out)
    out_path.parent.mkdir(parents=True, exist_ok=True)
    raw_fh = open(out_path.with_suffix(".frames.jsonl"), "a", encoding="utf-8")
    events = []

    def emit(ev, **kw):
        rec = {"event": ev, "ts_utc": utc_now(), **kw}
        events.append(rec)
        print(json.dumps(rec, ensure_ascii=False), flush=True)

    a = Client("alice", tokens["alice"], args.ws_url, raw_fh)
    b = Client("bob", tokens["bob"], args.ws_url, raw_fh)
    await a.connect()
    await b.connect()
    await asyncio.sleep(0.3)
    # preheat C2C peer lease
    preheat_id = "lm-preheat-" + uuid.uuid4().hex[:10]
    pm = a.mark()
    await a.send({"id": preheat_id, "type": "C2C", "from": str(tokens["alice"]["uid"]),
                  "to": str(tokens["bob"]["uid"]), "msg_type": "text",
                  "action": "journal_c2c_lease", "created_at": now_ms(), "payload": {}})
    pre = await a.wait_for(lambda f: f.get("id") == preheat_id and f.get("type") == "C2C_SERVER_ACK",
                           10, start=pm)
    emit("preheat_lease", ok=bool(pre))
    mid = args.msg_id or ("lm-" + uuid.uuid4().hex)
    content = args.content or ("pg30v52/lm/pre/" + mid)
    res = await send_c2c(a, b, a, b, mid, content)
    emit("pre_send", msg_id=mid, content=content, **res)
    state = {
        "msg_id": mid, "content": content, "conv_seq": res.get("conv_seq"),
        "pre_accepted": res.get("accepted"), "pre_delivered": res.get("delivered"),
        "pre_client_ack_confirm": res.get("client_ack_confirm"),
        "pre_sent_epoch": time.time(),
    }
    Path(args.state_file).write_text(json.dumps(state, ensure_ascii=False, indent=2), encoding="utf-8")
    await a.close()
    await b.close()
    raw_fh.close()
    out_path.write_text(json.dumps(events, ensure_ascii=False, indent=2), encoding="utf-8")
    ok = res.get("accepted") and res.get("delivered") and res.get("client_ack_confirm")
    print(json.dumps({"phase": "pre", "ok": bool(ok), "msg_id": mid, "conv_seq": res.get("conv_seq")}))
    return 0 if ok else 1


async def phase_post(args):
    tokens = json.loads(Path(args.tokens_file).read_text())
    state = json.loads(Path(args.state_file).read_text())
    out_path = Path(args.out)
    out_path.parent.mkdir(parents=True, exist_ok=True)
    raw_fh = open(out_path.with_suffix(".frames.jsonl"), "a", encoding="utf-8")
    events = []

    def emit(ev, **kw):
        rec = {"event": ev, "ts_utc": utc_now(), "epoch": time.time(), **kw}
        events.append(rec)
        print(json.dumps(rec, ensure_ascii=False), flush=True)

    # 1. read back pre-rekey message through bob's offline device (WAL-backed)
    page_rows = []
    cursor = "wal:start"
    for _ in range(10):
        st, d = offline_get(args.http_base, tokens["bob2"], args.bob2_did,
                            {"limit": 200, "did": args.bob2_did, "c2c_cursor": cursor})
        if st != 200 or not isinstance(d, dict) or d.get("code") != 0:
            emit("offline_page_error", status=st, code=d.get("code") if isinstance(d, dict) else None)
            break
        sec = (d.get("payload") or {}).get("c2c") or {}
        page_rows.extend(sec.get("list", []))
        if not sec.get("has_more"):
            break
        cursor = sec.get("next_cursor") or "wal:start"
    hit = [r for r in page_rows if r.get("id") == state["msg_id"]]
    readback = (len(hit) == 1
                and (hit[0].get("payload") or {}).get("content") == state["content"]
                and hit[0].get("conv_seq") == state["conv_seq"])
    emit("pre_rekey_readback", found=len(hit), ok=bool(readback),
         expected_conv_seq=state["conv_seq"],
         observed_conv_seq=hit[0].get("conv_seq") if hit else None,
         offline_page_rows=len(page_rows))

    # 2. send a post-rekey message
    a = Client("alice", tokens["alice"], args.ws_url, raw_fh)
    b = Client("bob", tokens["bob"], args.ws_url, raw_fh)
    await a.connect()
    await b.connect()
    await asyncio.sleep(0.3)
    preheat_id = "lm-post-preheat-" + uuid.uuid4().hex[:10]
    pm = a.mark()
    await a.send({"id": preheat_id, "type": "C2C", "from": str(tokens["alice"]["uid"]),
                  "to": str(tokens["bob"]["uid"]), "msg_type": "text",
                  "action": "journal_c2c_lease", "created_at": now_ms(), "payload": {}})
    pre = await a.wait_for(lambda f: f.get("id") == preheat_id and f.get("type") == "C2C_SERVER_ACK",
                           10, start=pm)
    emit("post_preheat_lease", ok=bool(pre))
    post_id = "lm-post-" + uuid.uuid4().hex
    post_content = "pg30v52/lm/post/" + post_id
    res = await send_c2c(a, b, a, b, post_id, post_content)
    emit("post_send", msg_id=post_id, content=post_content, **res)
    await a.close()
    await b.close()
    raw_fh.close()

    # 3. PG projection rows + journal checkpoint check
    pg_result = {}
    try:
        import psycopg
        pw = Path(args.pg_password_file).read_text(encoding="utf-8").strip()
        with psycopg.connect(host=args.pg_host, port=args.pg_port, user=args.pg_user,
                             dbname=args.pg_db, password=pw, connect_timeout=3) as conn:
            for label, mid, seq in (("pre", state["msg_id"], state["conv_seq"]),
                                    ("post", post_id, res.get("conv_seq"))):
                rows = conn.execute(
                    "SELECT count(*), min(conv_seq) FROM public.msg_c2c "
                    "WHERE msg_id=%s AND from_id=%s AND to_id=%s",
                    (mid, int(tokens["alice"]["uid"]), int(tokens["bob"]["uid"]))).fetchone()
                pg_result[label] = {"rows": rows[0], "conv_seq": rows[1], "expected_conv_seq": seq}
            cp = conn.execute(
                "SELECT last_partition_seq FROM public.msg_journal_projector_checkpoint "
                "WHERE partition_key=%s", ("c2c:%d:%d" % tuple(sorted((int(tokens["alice"]["uid"]),
                                                                       int(tokens["bob"]["uid"])))),)).fetchone()
            pg_result["c2c_checkpoint"] = cp[0] if cp else None
            cut = conn.execute(
                "SELECT cutover_epoch, journal_start_seq, conv_start_seq FROM public.msg_journal_c2c_cutover "
                "WHERE partition_key=%s AND state='active'",
                ("c2c:%d:%d" % tuple(sorted((int(tokens["alice"]["uid"]), int(tokens["bob"]["uid"])))),)).fetchone()
            pg_result["cutover"] = {"epoch": cut[0], "journal_start_seq": cut[1], "conv_start_seq": cut[2]} if cut else None
    except Exception as exc:
        pg_result["error"] = f"{type(exc).__name__}:{exc}"
    # wait briefly for journal projection
    for _ in range(20):
        if pg_result.get("post", {}).get("rows") == 1 and pg_result.get("pre", {}).get("rows") == 1:
            break
        await asyncio.sleep(0.5)
        try:
            import psycopg
            pw = Path(args.pg_password_file).read_text(encoding="utf-8").strip()
            with psycopg.connect(host=args.pg_host, port=args.pg_port, user=args.pg_user,
                                 dbname=args.pg_db, password=pw, connect_timeout=3) as conn:
                for label, mid, seq in (("pre", state["msg_id"], state["conv_seq"]),
                                        ("post", post_id, res.get("conv_seq"))):
                    rows = conn.execute(
                        "SELECT count(*), min(conv_seq) FROM public.msg_c2c "
                        "WHERE msg_id=%s AND from_id=%s AND to_id=%s",
                        (mid, int(tokens["alice"]["uid"]), int(tokens["bob"]["uid"]))).fetchone()
                    pg_result[label] = {"rows": rows[0], "conv_seq": rows[1], "expected_conv_seq": seq}
                cp = conn.execute(
                    "SELECT last_partition_seq FROM public.msg_journal_projector_checkpoint WHERE partition_key=%s",
                    ("c2c:%d:%d" % tuple(sorted((int(tokens["alice"]["uid"]), int(tokens["bob"]["uid"])))),)).fetchone()
                pg_result["c2c_checkpoint"] = cp[0] if cp else None
        except Exception:
            pass

    pre_ok = bool(state.get("pre_accepted") and state.get("pre_delivered")
                  and state.get("pre_client_ack_confirm") and readback)
    post_ok = bool(res.get("accepted") and res.get("delivered") and res.get("client_ack_confirm")
                   and pg_result.get("post", {}).get("rows") == 1
                   and pg_result.get("pre", {}).get("rows") == 1)
    summary = {
        "pre_msg_id": state["msg_id"], "pre_conv_seq": state.get("conv_seq"),
        "pre_readback_ok": bool(readback),
        "post_msg_id": post_id, "post_conv_seq": res.get("conv_seq"),
        "post_ack": res.get("accepted"), "post_delivered": res.get("delivered"),
        "post_client_ack_confirm": res.get("client_ack_confirm"),
        "pg": pg_result, "pre_ok": pre_ok, "post_ok": post_ok,
        "ok": bool(pre_ok and post_ok),
    }
    emit("lm_post_summary", **summary)
    out_path.write_text(json.dumps(events, ensure_ascii=False, indent=2), encoding="utf-8")
    print(json.dumps(summary, ensure_ascii=False))
    return 0 if summary["ok"] else 1


def main():
    p = argparse.ArgumentParser()
    sub = p.add_subparsers(dest="phase", required=True)
    for name in ("pre", "post"):
        sp = sub.add_parser(name)
        sp.add_argument("--ws-url", default="ws://127.0.0.1:26825/api/v1/ws")
        sp.add_argument("--http-base", default="http://127.0.0.1:26825")
        sp.add_argument("--tokens-file", default="/private/tmp/pg30v52-a5/acc/session.json")
        sp.add_argument("--out", required=True)
        sp.add_argument("--state-file", default="/private/tmp/pg30v52-a5/evidence/lm-state.json")
        sp.add_argument("--pg-host", default="127.0.0.1")
        sp.add_argument("--pg-port", type=int, default=25825)
        sp.add_argument("--pg-user", default="imboy_user")
        sp.add_argument("--pg-db", default="imboy_v1")
        sp.add_argument("--pg-password-file", default="/private/tmp/pg30v52-a5/acc/pg.pw")
        if name == "pre":
            sp.add_argument("--msg-id", default=None)
            sp.add_argument("--content", default=None)
        else:
            sp.add_argument("--bob2-did", default="88021")
    args = p.parse_args()
    if args.phase == "pre":
        sys.exit(asyncio.run(phase_pre(args)))
    sys.exit(asyncio.run(phase_post(args)))


if __name__ == "__main__":
    main()
