#!/usr/bin/env python3
"""pg30acc ws_load.py — PG30 停库窗口并发流量发生器。

每个 --role 一个持久 WS 客户端（断线自动重连，贯穿 journal/backend 重启窗口）：
  * sender 周期性发 C2C（对 --peers 中每个对端）与 C2G（仅 bob 对 --gid），ID 递增不重发；
  * 全部帧记录到 --out jsonl（ts_monotonic/ts_utc/role/dir/frame）；
  * 收到 C2C/C2G 下行即回 CLIENT_ACK,type,msgid,did，并记录 CLIENT_ACK_CONFIRM；
  * --heartbeat N 时按真实客户端行为发应用层心跳（Flutter v1：每 60s 文本 "ping"，
    pong 20s 未到判死；服务端在会话租约墙后会以关闭帧应答心跳）；
  * 结束时打印角色级统计（sent/server_acked/received/client_acked/errors/reconnects）。

例:
  python3 ws_load.py --ws ws://127.0.0.1:19381/api/v1/ws \
    --role alice=@/tmp/acc/alice1.token --role bob=@/tmp/acc/bob1.token \
    --uid alice=81001 --uid bob=81002 --peers alice=bob,carol --peers bob=alice \
    --gid 1940xxxxxxxx --out traffic.jsonl --duration 2100
"""
import argparse
import asyncio
import json
import signal
import sys
import time

try:
    import websockets
except ImportError:
    print("ERROR: python3 websockets package missing. pip3 install 'websockets>=14,<17'", file=sys.stderr)
    raise SystemExit(127)


def parse_kv(pairs):
    out = {}
    for item in pairs or []:
        k, _, v = item.partition("=")
        out[k.strip()] = v.strip()
    return out


def resolve_token(v):
    if v.startswith("@"):
        with open(v[1:], "r") as f:
            return f.read().strip()
    return v


class Role:
    def __init__(self, name, token, uid, did, peers, gid, ws_url, interval, out, duration,
                 peer_uids=None, heartbeat=0):
        self.name = name
        self.token = token
        self.uid = uid
        self.peer_uids = peer_uids or {}
        self.did = did or f"{name}-acc"
        self.peers = peers or []
        self.gid = gid
        self.ws_url = ws_url
        self.interval = interval
        self.out_path = out
        self.duration = duration
        self.heartbeat = heartbeat
        self.pong_timeout = 20
        self.pong = asyncio.Event()
        self.stats = {"sent": 0, "server_acked": 0, "received": 0,
                      "client_acked": 0, "ack_confirmed": 0, "errors": 0, "reconnects": 0,
                      "heartbeats": 0, "heartbeat_failed": 0}
        self.connected_at = None
        self.stop_flag = False
        self.seq = 0

    def log(self, direction, frame):
        rec = {"ts_monotonic": round(time.monotonic(), 3),
               "ts_utc": time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime()),
               "role": self.name, "dir": direction, "frame": frame}
        with open(self.out_path, "a") as f:
            f.write(json.dumps(rec, ensure_ascii=False) + "\n")

    def next_id(self, kind):
        self.seq += 1
        return f"pg30acc-{kind}-{self.name}-{self.seq}-{int(time.time())}"

    async def connect(self):
        headers = [
            ("authorization", f"Bearer {self.token}"),
            ("did", self.did),
            ("cos", "mac"),
            ("vsn", "1.0.0"),
        ]
        return await websockets.connect(self.ws_url, additional_headers=headers,
                                        subprotocols=["imboy-json", "text"],
                                        ping_interval=10, ping_timeout=20,
                                        max_size=10 * 1024 * 1024)

    def c2c_frame(self, peer):
        mid = self.next_id("c2c")
        peer_uid = str(self.peer_uids.get(peer, peer))
        text = f"pg30acc load {self.name}->{peer} seq={self.seq}"
        return {"id": mid, "type": "C2C", "from": str(self.uid), "to": peer_uid,
                "msg_type": "text", "created_at": int(time.time() * 1000),
                "payload": {"content": text}}, mid

    def c2g_frame(self):
        mid = self.next_id("c2g")
        text = f"pg30acc load {self.name}->group seq={self.seq}"
        return {"id": mid, "type": "C2G", "from": str(self.uid), "to": str(self.gid),
                "msg_type": "text", "created_at": int(time.time() * 1000),
                "payload": {"content": text}}, mid

    async def prepare_leases(self, ws):
        """对每个 peer 发 journal_c2c_lease 预热帧（受理租据；需 PG 健康）。"""
        for peer in self.peers:
            peer_uid = str(self.peer_uids.get(peer, peer))
            frame = {"id": self.next_id("prep"), "type": "C2C", "from": str(self.uid),
                     "to": peer_uid, "msg_type": "text", "action": "journal_c2c_lease",
                     "created_at": int(time.time() * 1000), "payload": {}}
            try:
                await ws.send(json.dumps(frame, ensure_ascii=False))
                self.log("send", frame)
            except Exception as e:  # noqa: BLE001
                self.log("send_error", {"error": str(e), "prep_peer": str(peer)})

    async def sender_loop(self, ws):
        while not self.stop_flag:
            frames = [self.c2c_frame(p) for p in self.peers]
            if self.gid:
                frames.append(self.c2g_frame())
            for f, mid in frames:
                if self.stop_flag:
                    return
                try:
                    await ws.send(json.dumps(f, ensure_ascii=False))
                    self.stats["sent"] += 1
                    self.log("send", f)
                except Exception as e:  # noqa: BLE001
                    self.stats["errors"] += 1
                    self.log("send_error", {"error": str(e), "id": mid})
                    raise
                await asyncio.sleep(0.2)
            await asyncio.sleep(self.interval)

    async def receiver_loop(self, ws):
        async for raw in ws:
            if raw == "pong":
                self.pong.set()
                self.log("recv", {"pong": True})
                continue
            try:
                frame = json.loads(raw)
            except (json.JSONDecodeError, TypeError):
                frame = {"raw": str(raw)[:500]}
            self.log("recv", frame)
            ftype = str(frame.get("type", ""))
            if "SERVER_ACK" in ftype:
                self.stats["server_acked"] += 1
            fid = str(frame.get("id") or frame.get("msg_id") or frame.get("msgid") or "")
            if ftype in ("C2C", "C2G") and fid:
                self.stats["received"] += 1
                try:
                    await ws.send(f"CLIENT_ACK,{ftype},{fid},{self.did}")
                    self.stats["client_acked"] += 1
                    self.log("send", {"client_ack": True, "type": ftype, "msg_id": fid})
                except Exception:  # noqa: BLE001
                    pass
            if "CLIENT_ACK_CONFIRM" in ftype:
                self.stats["ack_confirmed"] += 1
            if "ERROR" in ftype.upper():
                self.stats["errors"] += 1

    async def heartbeat_loop(self, ws):
        """应用层心跳（Flutter v1 客户端同款）：每 heartbeat 秒发文本 "ping"，
        pong 超过 pong_timeout 未到即判定连接已死（抛出 → 触发重连）。"""
        while not self.stop_flag:
            await asyncio.sleep(self.heartbeat)
            if self.stop_flag:
                return
            self.pong.clear()
            started = time.monotonic()
            try:
                await ws.send("ping")
                self.log("send", {"heartbeat": "ping"})
            except Exception as e:  # noqa: BLE001
                self.stats["heartbeat_failed"] += 1
                self.log("info", {"event": "heartbeat_send_failed", "error": str(e)})
                raise
            try:
                await asyncio.wait_for(self.pong.wait(), timeout=self.pong_timeout)
            except (TimeoutError, asyncio.TimeoutError):
                self.stats["heartbeat_failed"] += 1
                self.log("info", {"event": "heartbeat_timeout", "pong_timeout_s": self.pong_timeout,
                                  "since_connect_s": round(started - self.connected_at, 1)})
                raise ConnectionError(f"heartbeat pong timeout after {self.pong_timeout}s")
            self.stats["heartbeats"] += 1
            self.log("info", {"event": "heartbeat", "latency_ms": round((time.monotonic() - started) * 1000),
                              "since_connect_s": round(started - self.connected_at, 1)})

    async def reporter_loop(self):
        last = dict(self.stats)
        while not self.stop_flag:
            await asyncio.sleep(15)
            delta = {k: self.stats[k] - last.get(k, 0) for k in self.stats}
            print(f"[{self.name}] stats={dict(self.stats)} delta15s={delta}", flush=True)
            last = dict(self.stats)

    async def run(self):
        deadline = time.monotonic() + self.duration if self.duration > 0 else None
        while not self.stop_flag:
            try:
                ws = await asyncio.wait_for(self.connect(), timeout=10)
                self.log("info", {"event": "connected"})
                if self.peers:
                    await self.prepare_leases(ws)
            except Exception as e:  # noqa: BLE001
                self.stats["errors"] += 1
                self.log("info", {"event": "connect_failed", "error": str(e)})
                await asyncio.sleep(3)
                continue
            stop_wait = asyncio.create_task(self._wait_stop())
            tasks = [asyncio.create_task(self.receiver_loop(ws)),
                     asyncio.create_task(self.sender_loop(ws)),
                     asyncio.create_task(self.reporter_loop()),
                     stop_wait]
            if self.heartbeat > 0:
                self.connected_at = time.monotonic()
                tasks.append(asyncio.create_task(self.heartbeat_loop(ws)))
            try:
                done, _ = await asyncio.wait(tasks, return_when=asyncio.FIRST_COMPLETED)
                crashed = [t for t in done if t is not stop_wait and t.exception()]
                if crashed:
                    self.stats["reconnects"] += 1
                    self.log("info", {"event": "session_error",
                                      "error": repr(crashed[0].exception())})
            finally:
                for t in tasks:
                    t.cancel()
                try:
                    await ws.close()
                except Exception:  # noqa: BLE001
                    pass
                self.log("info", {"event": "disconnected"})
            if not self.stop_flag:
                await asyncio.sleep(3)

    async def _wait_stop(self):
        while not self.stop_flag:
            await asyncio.sleep(0.5)
            if self.duration > 0 and time.monotonic() >= self._deadline():
                self.stop_flag = True
                return

    def _deadline(self):
        return self._start + self.duration

    def start(self):
        self._start = time.monotonic()


async def main_async(args):
    roles_cfg = parse_kv(args.role)
    dids = parse_kv(args.did)
    peers = {k: [p for p in v.split(",") if p] for k, v in parse_kv(args.peers).items()}
    uids = {k: int(v) for k, v in parse_kv(args.uid).items()}
    roles = []
    for name, tokv in roles_cfg.items():
        role = Role(
            name=name, token=resolve_token(tokv), uid=uids.get(name, 0),
            did=dids.get(name), peers=peers.get(name, []),
            gid=str(args.gid) if args.gid and name == "bob" else None,
            ws_url=args.ws, interval=args.interval, out=args.out,
            duration=args.duration, peer_uids=uids,
            heartbeat=args.heartbeat,
        )
        role.start()
        roles.append(role)
    tasks = [asyncio.create_task(r.run()) for r in roles]
    stop = asyncio.Event()
    loop = asyncio.get_event_loop()
    for sig in (signal.SIGINT, signal.SIGTERM):
        loop.add_signal_handler(sig, stop.set)
    stop_task = asyncio.create_task(stop.wait())
    if args.duration > 0:
        await asyncio.wait([stop_task, asyncio.gather(*tasks, return_exceptions=True)],
                           return_when=asyncio.FIRST_COMPLETED)
    else:
        await stop.wait()
    for r in roles:
        r.stop_flag = True
    for t in tasks:
        t.cancel()
    await asyncio.gather(*tasks, return_exceptions=True)
    print("=== ws_load final stats ===")
    for r in roles:
        print(f"{r.name}: {dict(r.stats)}")


def main():
    p = argparse.ArgumentParser()
    p.add_argument("--ws", required=True)
    p.add_argument("--role", action="append", required=True, help="name=token(@file)")
    p.add_argument("--uid", action="append", default=[], help="name=uid")
    p.add_argument("--did", action="append", default=[], help="name=did")
    p.add_argument("--peers", action="append", default=[], help="name=peer1,peer2")
    p.add_argument("--gid", default=None, help="C2G 目标群（bob 发送）")
    p.add_argument("--interval", type=int, default=5)
    p.add_argument("--out", required=True)
    p.add_argument("--duration", type=int, default=0)
    p.add_argument("--heartbeat", type=int, default=0,
                   help="应用层心跳间隔秒数（0=不发；真实客户端为 60）")
    args = p.parse_args()
    try:
        asyncio.run(main_async(args))
    except KeyboardInterrupt:
        pass


if __name__ == "__main__":
    main()
