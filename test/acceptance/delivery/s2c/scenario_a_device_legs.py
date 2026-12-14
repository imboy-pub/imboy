#!/usr/bin/env python3
"""场景 A 恢复后的设备侧腿（原样调用 s2c_pg30.py 引擎的 check_devices）。

引擎在 post-restore 段更早的位置中止时（第二跑：时间戳式离线补拉被回 503，
GAPS G15），「逐 DID 离线补拉、丢一次 ACK 再拉、Bob 首设备 WS ACK」这段没有执行。
本脚本读取那一跑 engine.jsonl 的 fixture_target / sender_reply 记录，按引擎同一
分类（compare_attempts）重建 accepted 动作，然后调用引擎同名函数。

只补这一段，不替代引擎完整协议探针，也不改变那一跑在租约墙处的判定。
时序上它晚于 PG 恢复若干分钟，因此不提供「恢复后多少秒内可补拉」的证据。
不改任何夹具（只 ACK 引擎那跑留下的通知）。

用法: python3 scenario_a_device_legs.py <engine.jsonl> <out_dir>
      env: TEST_WS_URL 与引擎同款身份变量（由 run_window_a.sh legs 提供）
"""
import asyncio
import json
import os
import sys
import time
from collections import defaultdict

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import s2c_pg30 as engine  # noqa: E402

ENGINE_LOG, OUT = sys.argv[1], sys.argv[2]
URL = os.environ["TEST_WS_URL"]
os.makedirs(OUT, exist_ok=True)


def emit(event, **kw):
    line = json.dumps({"event": event, "time": time.time(), **kw}, ensure_ascii=False, default=str)
    print(line, flush=True)
    with open(os.path.join(OUT, "device-legs.jsonl"), "a", encoding="utf-8") as fh:
        fh.write(line + "\n")


engine.emit = emit


async def main():
    records = [json.loads(line) for line in open(ENGINE_LOG, encoding="utf-8") if line.strip()]
    targets = {r["operation"]: r for r in records if r.get("event") == "fixture_target"}
    attempts = defaultdict(list)
    for r in records:
        if r.get("event") == "sender_reply":
            attempts[r["operation"]].append((r["outcome"], engine.Receipt(**r["wal"]) if r["wal"] else None))
    accepted, refused, uncertain = {}, 0, []
    for mid, t in targets.items():
        a = engine.Action(t["action"].replace("_DEL_EVERYONE", ""), t["target"], t["scope"], mid,
                          author=str(t["original_author"]))
        outcome, receipt = engine.compare_attempts(attempts.get(mid, []))
        if outcome == "accepted":
            accepted[a] = receipt
        elif outcome == "refused":
            refused += 1
        else:
            uncertain.append(a)
    sender = engine.device("ALICE")
    # 与引擎相同的设备顺序：Bob 两个设备在前（第二个设备是重复拉取的观测点）。
    devices = (sender,) + tuple(
        engine.device(*roles) for roles in (("BOB",), ("BOB2", "BOB"), ("CAROL",), ("ALICE",), ("ALICE2", "ALICE")))
    emit("device_legs_start", engine_log=ENGINE_LOG, accepted=len(accepted), refused=refused,
         uncertain=len(uncertain), devices=[(d.role, d.uid, d.did) for d in devices])
    if accepted:
        await engine.check_devices(URL, sender, devices[1:], accepted, None, uncertain)
    emit("device_legs_complete", accepted=len(accepted), refused=refused, uncertain=len(uncertain))


if __name__ == "__main__":
    asyncio.run(main())
