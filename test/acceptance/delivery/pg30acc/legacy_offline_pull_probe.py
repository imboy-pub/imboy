#!/usr/bin/env python3
"""旧式（无游标）离线补拉 vs 游标补拉——只读对照探针（隔离验收栈）。

背景（GAPS G15）：msg_journal_c2c_offline 的扫描预算 SCAN_MAX=512 按留存引用条数
扣减（已确认的引用也占预算）。时间戳式客户端的游标固定为 0：设备最早的未确认引用
之前若已有 >=512 条已确认引用，整页全被过滤，response(legacy, [], _, true) 回
unavailable → HTTP 503（同一响应里的 S2C 通知段也拿不到），且每次重试都从 0 重扫。
引用要等 1 小时重放窗过期才回收，所以这在该窗口内持续成立。
带 c2c_cursor 的拉取（Flutter message_offline.dart 恒带）用 next_cursor 续扫，不受影响。

对每个角色各拉一次旧式与一次游标首页，并沿游标走完，记录两种拉取的状态码与
行数（不打印 token 与消息内容）。判定：
  - 旧式 503 且游标 200 = G15 现象成立；
  - 旧式 200 = 该设备前 512 条引用里有未确认的（或引用已出重放窗）。
可选 --ack-pending ROLE 是唯一的写步骤：用公开 offline_ack 接口确认该设备待补的
C2C（与客户端同源），再对照一次——旧式拉取在积压清空后是否仍然 503。
用法: python3 legacy_offline_pull_probe.py <out_dir> [--ack-pending ROLE]
      env: HTTP_URL 与引擎同款身份变量（由 run_window_a.sh pull-probe [ROLE] 提供）
"""
import http.client
import json
import os
import sys
import time
from urllib.parse import urlencode, urlsplit

OUT = sys.argv[1]
ACK_ROLE = None
if sys.argv[2:3] == ["--ack-pending"]:
    if len(sys.argv) != 4:
        sys.exit("usage: legacy_offline_pull_probe.py <out_dir> [--ack-pending ROLE]")
    ACK_ROLE = sys.argv[3]
URL = os.environ["HTTP_URL"]
os.makedirs(OUT, exist_ok=True)
ROLES = ("ALICE", "ALICE2", "BOB", "BOB2", "CAROL")
MAX_PAGES = 60


def emit(event, **kw):
    line = json.dumps({"event": event, "time": time.time(), **kw}, ensure_ascii=False, default=str)
    print(line, flush=True)
    with open(os.path.join(OUT, "pull-probe.jsonl"), "a", encoding="utf-8") as fh:
        fh.write(line + "\n")


def headers(did, token):
    return {"authorization": "Bearer " + token, "did": did, "cos": "mac", "vsn": "1.0.0"}


def request(method, path, did, token, body=None):
    u = urlsplit(URL)
    conn = http.client.HTTPConnection(u.hostname, u.port, timeout=8)
    h = headers(did, token)
    if body is not None:
        h["content-type"] = "application/json"
    try:
        conn.request(method, path, None if body is None else json.dumps(body), headers=h)
        resp = conn.getresponse()
        raw = resp.read()
    finally:
        conn.close()
    try:
        return resp.status, json.loads(raw)
    except ValueError:
        return resp.status, {}


def pull(did, token, extra=None):
    query = {"did": did, "limit": 100, **(extra or {})}
    return request("GET", "/api/v1/msg/offline?" + urlencode(query), did, token)


def c2c_page(body):
    page = (body.get("payload") or {}).get("c2c") or {}
    return page, len(page.get("list") or []), bool(page.get("has_more")), page.get("next_cursor")


def probe(role, phase="before_ack"):
    did, token = os.environ[role + "_DID"], os.environ[role + "_TOKEN"]
    legacy_status, body = pull(did, token)
    payload = body.get("payload")
    emit("legacy_pull", phase=phase, role=role, did=did, status=legacy_status, code=body.get("code"),
         sections=sorted(payload) if isinstance(payload, dict) else [])
    status, body = pull(did, token, {"c2c_cursor": "wal:start"})
    _, rows, more, cursor = c2c_page(body)
    s2c_rows = len(((body.get("payload") or {}).get("s2c") or {}).get("list") or [])
    emit("cursor_pull", phase=phase, role=role, did=did, status=status, code=body.get("code"),
         c2c_rows=rows, has_more=more, next_cursor=cursor, s2c_rows=s2c_rows)
    # 走完游标链：总页数/行数，以及第一个带行的页（= 未确认引用排在多少引用之后）。
    pages, total, first_with_rows = 1, rows, (1 if rows else None)
    while more and pages < MAX_PAGES and cursor and cursor != "wal:start":
        status, body = pull(did, token, {"c2c_cursor": cursor})
        _, rows, more, cursor = c2c_page(body)
        pages += 1
        total += rows
        if rows and first_with_rows is None:
            first_with_rows = pages
    emit("cursor_walk", phase=phase, role=role, did=did, pages=pages, rows_total=total,
         first_page_with_rows=first_with_rows, complete=not more, last_cursor=cursor)
    return {"role": role, "did": did, "legacy_status": legacy_status, "cursor_status": status,
            "walk_pages": pages, "rows_total": total, "walk_complete": not more}


def ack_pending(role):
    did, token = os.environ[role + "_DID"], os.environ[role + "_TOKEN"]
    ids, more, cursor, pages = [], True, "wal:start", 0
    while more and pages < MAX_PAGES:
        _, body = pull(did, token, {"c2c_cursor": cursor})
        page, _, more, cursor = c2c_page(body)
        ids += [row["id"] for row in page.get("list") or []]
        pages += 1
    status, body = request("POST", "/api/v1/msg/offline_ack", did, token,
                           {"type": "c2c", "msg_ids": ids, "did": did})
    emit("ack_pending", role=role, did=did, acknowledged=len(ids), status=status, code=body.get("code"),
         processed_count=(body.get("payload") or {}).get("processed_count"))
    return status == 200 and (body.get("payload") or {}).get("processed_count") == len(ids)


def main():
    emit("pull_probe_start", roles=list(ROLES), url=urlsplit(URL).netloc, ack_role=ACK_ROLE)
    rows = [probe(role) for role in ROLES]
    emit("legacy_vs_cursor", refused_roles=[r["role"] for r in rows if r["legacy_status"] != 200], rows=rows)
    if ACK_ROLE:
        if ACK_ROLE not in ROLES:
            sys.exit("unknown role: " + ACK_ROLE)
        if not ack_pending(ACK_ROLE):
            sys.exit("acknowledging the pending page failed for " + ACK_ROLE)
        after = probe(ACK_ROLE, "after_ack")
        emit("legacy_after_empty_backlog", role=ACK_ROLE, legacy_status=after["legacy_status"],
             cursor_status=after["cursor_status"], cursor_rows_total=after["rows_total"])


if __name__ == "__main__":
    main()
