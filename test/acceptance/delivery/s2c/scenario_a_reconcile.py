#!/usr/bin/env python3
"""场景 A 真实 1800s 跑的恢复后 PG 对账（复用 s2c_pg30.py 引擎自身判据，只读）。

引擎在租约墙处断连，post-restore 段未执行；本脚本读取该跑 engine.jsonl 的
fixture_target / sender_reply 记录，用引擎同名函数对隔离 PG 做只读对账：
  - accepted：墓碑投影行（event_id/原 conv_seq/hidden_for_uid/游标）与原消息行不变；
  - refused：原消息行仍在且无墓碑。
不改任何数据，不替代引擎完整协议探针（设备侧 ACK/离线补拉腿不在本脚本范围）。
用法: python3 scenario_a_reconcile.py <engine.jsonl> <out_dir>
"""
import asyncio
import json
import os
import sys
from collections import defaultdict
from dataclasses import asdict

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import s2c_pg30 as engine  # noqa: E402

ENGINE_LOG, OUT = sys.argv[1], sys.argv[2]
CONSUMER = os.environ.get("TEST_PROJECTOR_CONSUMER", "postgres-projector-v1")
os.makedirs(OUT, exist_ok=True)


def emit(event, **kw):
    line = json.dumps({"event": event, **kw}, ensure_ascii=False, default=str)
    print(line, flush=True)
    with open(os.path.join(OUT, "reconcile.jsonl"), "a", encoding="utf-8") as fh:
        fh.write(line + "\n")


async def main():
    records = [json.loads(line) for line in open(ENGINE_LOG, encoding="utf-8") if line.strip()]
    targets = {r["operation"]: r for r in records if r.get("event") == "fixture_target"}
    # 停库前引擎已把原消息 conv_seq 记入 source_projection_observed（原行随后被删除，
    # 事后再读原行不可行，也不应重算）。
    originals = {r["operation"]: r["original_conv_seq"] for r in records
                 if r.get("event") == "source_projection_observed"}
    attempts = defaultdict(list)
    for r in records:
        if r.get("event") == "sender_reply":
            attempts[r["operation"]].append((r["outcome"], engine.Receipt(**r["wal"]) if r["wal"] else None))
    sender = engine.Device("ALICE", "81001", "88011", "")
    emit("reconcile_start", engine_log=ENGINE_LOG, consumer=CONSUMER, actions=len(targets),
         candidate={r["repository"]: r["sha"] for r in records if r.get("event") == "candidate_supplied"})
    verdicts, failures = [], 0
    for mid, t in targets.items():
        a = engine.Action(t["action"].replace("_DEL_EVERYONE", ""), t["target"], t["scope"], mid,
                          author=str(t["original_author"]))
        results = attempts.get(mid, [])
        outcome, receipt = engine.compare_attempts(results)
        present = await engine.targets_exist([a], sender, 1)
        rows = await asyncio.to_thread(engine.projection_rows, a, sender, CONSUMER)
        emit("first_observation", action=t["action"], operation=mid, target=t["target"], outcome=outcome,
             attempts=[s for s, _ in results], original_present=present, projection_rows=rows,
             wal=asdict(receipt) if receipt else None)
        if outcome == "accepted":
            seq = originals[mid]
            position = await asyncio.to_thread(engine.source_position, a, sender, CONSUMER, seq)
            ok = engine.projected(rows, receipt, sender, a, seq)
            emit("delete_projection", action=t["action"], target=t["target"], event_id=rows[0][0] if rows else None,
                 original_conv_seq=seq, hidden_for_uid=rows[0][2] if rows else None,
                 pg_checkpoint=rows[0][3] if rows else None, wal_seq=receipt.seq, source_position=position,
                 original_present=present, projected=ok)
            # 与引擎同一判据：DEL_EVERYONE 投影后原行应消失（仅 DEL_FOR_ME 保留）。
            passed = ok and present == a.private
            verdicts.append((mid, "PASS" if passed else "FAIL"))
            failures += 0 if passed else 1
        elif outcome == "refused":
            ok = present and not rows
            emit("refusal_left_no_tombstone", action=t["action"], target=t["target"], original_present=present,
                 projection_rows=rows, ok=ok)
            verdicts.append((mid, "PASS" if ok else "FAIL"))
            failures += 0 if ok else 1
        else:
            verdicts.append((mid, "UNCERTAIN"))
            failures += 1
    emit("reconcile_complete", verdicts=verdicts, failures=failures)


if __name__ == "__main__":
    asyncio.run(main())
