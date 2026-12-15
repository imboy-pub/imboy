#!/usr/bin/env python3
"""频道 webhook 入站：停库期未知 token 的应答语义探针（隔离验收栈）。

PG30 审计 D2：channel_webhook 入站查找把存储故障折叠成「无此 token」→ 回 404（调用方
会误判 token 失效而轮换）。修复（commit 7164b9d49）后 Repo 把「无此行」(not_found) 与
「查询失败」({error, Reason}) 分开，DS 短路 storage_unavailable，handler 回 503。
本探针在隔离栈上实测三步（每次用不同 token，避开 token 桶限流）：
  1) PG 运行中，未知 token        → 404 {"ok":false,"error":"not_found"}
  2) PG 停（docker stop），同后端  → 503 {"ok":false,"error":"storage_unavailable"}
  3) PG 恢复（docker start）后     → 404（自愈，无人工动作）
只操作一次性测试容器（重启策略必须为空/no）；安全收尾：无论结果如何都启动 PG 并
等待 pg_isready。不打印任何 token 原文（只用随机生成值，也不回显）。
用法: python3 webhook_outage_probe.py <out_dir>
      env: HTTP_URL, PG_CONTAINER_ID, PG_PORT, PG_USER, PG_DB（由 run_window_a.sh webhook-probe 提供）
"""
import http.client
import json
import os
import secrets
import subprocess
import sys
import time
from urllib.parse import urlsplit

OUT = sys.argv[1]
URL = os.environ["HTTP_URL"]
PG_ID = os.environ["PG_CONTAINER_ID"]
HTTP_TIMEOUT = float(os.environ.get("WEBHOOK_PROBE_TIMEOUT_S", "90"))
os.makedirs(OUT, exist_ok=True)
U = urlsplit(URL)


def emit(event, **kw):
    line = json.dumps({"event": event, "time": time.time(), **kw}, ensure_ascii=False, default=str)
    print(line, flush=True)
    with open(os.path.join(OUT, "webhook-outage.jsonl"), "a", encoding="utf-8") as fh:
        fh.write(line + "\n")


def docker(*args, timeout=120):
    proc = subprocess.run(["docker", *args], capture_output=True, text=True, timeout=timeout)
    return proc.returncode, (proc.stdout + proc.stderr).strip()[-200:]


def pg_running():
    _, out = docker("inspect", "--format", "{{.State.Running}}", PG_ID)
    return out == "true"


def pg_ready(limit=120):
    deadline = time.monotonic() + limit
    while time.monotonic() < deadline:
        code, _ = docker("exec", PG_ID, "pg_isready", "-U", os.environ.get("PG_USER", "imboy_user"),
                         "-d", os.environ.get("PG_DB", "imboy_v1"), timeout=10)
        if code == 0:
            return True
        time.sleep(1)
    return False


def post_webhook(token):
    """POST /api/v1/webhook/channel/<token>，body {"text": "..."}；返回 (status, body)。

    停库期连接池取连接没有调用方时限（elib_pg:with_conn_legacy 的 pooler:take_member
    默认无限等），所以 HTTP 超时必须长于业务等待：超时按 status=None 记一条观察，不
    中断探针（finally 仍会启动 PG）。"""
    conn = http.client.HTTPConnection(U.hostname, U.port, timeout=HTTP_TIMEOUT)
    try:
        body = json.dumps({"text": "pg30 webhook outage probe"})
        conn.request("POST", "/api/v1/webhook/channel/" + token, body, headers={
            "content-type": "application/json", "content-length": str(len(body))})
        resp = conn.getresponse()
        raw = resp.read()
    except TimeoutError:
        return None, {"error": "client_timeout"}
    finally:
        conn.close()
    try:
        return resp.status, json.loads(raw)
    except ValueError:
        return resp.status, {}


def step(name, token, expect_status, expect_error):
    started = time.monotonic()
    status, body = post_webhook(token)
    latency_ms = round((time.monotonic() - started) * 1000)
    ok = status == expect_status and body.get("error") == expect_error
    emit(name, status=status, error=body.get("error"), ok=body.get("ok"), latency_ms=latency_ms,
         expected_status=expect_status, expected_error=expect_error, matched=ok)
    return ok


def main():
    restart = docker("inspect", "--format", "{{.HostConfig.RestartPolicy.Name}}", PG_ID)[1]
    if restart not in ("", "no"):
        sys.exit("refuse: test PG container has restart policy " + restart)
    emit("start", mode="webhook_inbound_outage_semantics", pg_container=PG_ID, http=U.netloc)
    results = {}
    try:
        if not pg_running():
            sys.exit("PG container is not running; start the stack first")
        results["pg_up_unknown_token"] = step("pg_up_unknown_token", "pg30probe-" + secrets.token_hex(8),
                                              404, "not_found")
        code, out = docker("stop", "--timeout", "15", PG_ID)
        emit("pg_stopped", rc=code, running=pg_running(), out=out)
        results["pg_stopped_unknown_token"] = step("pg_stopped_unknown_token", "pg30probe-" + secrets.token_hex(8),
                                                   503, "storage_unavailable")
    finally:
        if not pg_running():
            code, out = docker("start", PG_ID)
            emit("pg_started", rc=code, running=pg_running(), out=out)
    ready = pg_ready()
    emit("pg_ready", ok=ready)
    if ready:
        # 恢复后池重连是异步的：轮询到 404（未知 token）而不是 503/超时，最多 60s。
        deadline = time.monotonic() + 60
        restored = None
        while time.monotonic() < deadline:
            started = time.monotonic()
            status, body = post_webhook("pg30probe-" + secrets.token_hex(8))
            if status == 404 and body.get("error") == "not_found":
                restored = True
                emit("pg_restored_unknown_token", status=status, error=body.get("error"),
                     ok=body.get("ok"), latency_ms=round((time.monotonic() - started) * 1000),
                     expected_status=404, expected_error="not_found", matched=True)
                break
            time.sleep(1)
        if restored is None:
            emit("pg_restored_unknown_token", matched=False, reason="no 404 within 60s after PG start")
        results["pg_restored_unknown_token"] = restored is True
    emit("webhook_outage_complete", results=results, all_matched=all(results.get(k) for k in
         ("pg_up_unknown_token", "pg_stopped_unknown_token", "pg_restored_unknown_token")))


if __name__ == "__main__":
    main()
