#!/usr/bin/env bash
# pg30acc run_window_bc.sh — 场景 B+C：停库期间 backend VM 重启（C）与 journal 应用级重启（B）。
#
# 前置: bootstrap_stack.sh up 已就绪且群 cutover 已激活；本脚本独占运行。
# 时序（默认，可经环境变量覆盖）:
#   T+0    启动 ws_load（贯穿全程，断线自动重连）
#   T+60   docker stop PG（停库起点，单调时钟记录）
#   T+240  backend VM 重启（场景 C）
#   T+540  journal 应用级重启（场景 B；Ra 从 WAL 重放）
#   T+960  docker start PG（恢复）
#   T+960..T+1260 排水观察窗
# 产物: $ACC_DIR/evidence/window-bc-*/  timeline + traffic + journal 状态快照 + 对账
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_ROOT="$(cd "$HERE/../../.." && pwd)"
ACC_DIR="${ACC_DIR:-/private/tmp/imboy-rel30-acc}"
PG_CONTAINER="${PG_CONTAINER:-imboy-rel30-acc-pg18}"
NODE_NAME="${NODE_NAME:-imboy-acc@127.0.0.1}"
CTL_COOKIE="${CTL_COOKIE:-imboy_rel30acc_cookie}"
HTTP_PORT="${HTTP_PORT:-19381}"
T_PG_STOP="${T_PG_STOP:-60}"
T_VM_RESTART="${T_VM_RESTART:-240}"
T_JOURNAL_RESTART="${T_JOURNAL_RESTART:-540}"
T_PG_START="${T_PG_START:-960}"
T_END="${T_END:-1260}"

set -a; . "$ACC_DIR/acc.env"; set +a
# bootstrap 的 PG_USER/PG_DB 是脚本内默认值，不落 acc.env；此处补齐（set -u 需要）
PG_USER="${PG_USER:-imboy_user}"
PG_DB="${PG_DB:-imboy_v1}"
# ws_load 依赖 websockets 包，固定用隔离栈 venv 解释器
PY_BIN="${PY_BIN:-$ACC_DIR/venv/bin/python}"
export IMBOY_CTL_NODE="$NODE_NAME" IMBOY_CTL_COOKIE="$CTL_COOKIE"
EVD="$ACC_DIR/evidence/window-bc-$(date -u +%Y%m%dT%H%M%SZ)"
mkdir -p "$EVD"
TRAFFIC="$EVD/traffic.jsonl"
TIMELINE="$EVD/timeline.txt"

say() { printf '[%s] %s\n' "$(date -u +%H:%M:%SZ)" "$*" | tee -a "$TIMELINE"; }
now_ms() { python3 -c 'import time; print(round(time.monotonic()*1000))'; }

backend_stop() { "$ACC_DIR/rel/imboy/bin/imboy" stop || true; }
backend_start() {
  ( cd "$ACC_DIR/rel/imboy" && \
    IMBOYENV=local \
    IMBOY_PG_HOST=127.0.0.1 IMBOY_PG_PORT="$PG_PORT" IMBOY_PG_PASSWORD="$PG_PASSWORD" \
    IMBOY_PG_USER="$PG_USER" IMBOY_PG_DATABASE="$PG_DB" \
    IMBOY_JWT_KEY="$JWT_KEY" IMBOY_ADM_COOKIE_SECRET="$ADM_COOKIE_SECRET" \
    IMBOY_POSTGRE_AES_KEY="$POSTGRE_AES_KEY" IMBOY_PASSWORD_SALT="$PASSWORD_SALT" \
    IMBOY_SOLIDIFIED_KEY="$SOLIDIFIED_KEY" IMBOY_SOLIDIFIED_KEY_IV="$SOLIDIFIED_KEY_IV" \
    IMBOY_CLUSTER_NODES="[]" \
    IMBOY_AUTO_MIGRATE=false \
    nohup ./bin/imboy daemon > "$ACC_DIR/logs/imboy-restart.out" 2>&1 )
}

say "window B+C start; imboy=$(git -C "$REPO_ROOT" rev-parse HEAD) journal=$(cd /private/tmp/imboy-journal-rel30 && git rev-parse HEAD)"

# T+0 流量启动（alice/bob/carol 互发 C2C + bob->群 C2G）
	GID="$(cat "$ACC_DIR/test_gid" 2>/dev/null || echo 0)"
	"$PY_BIN" "$HERE/ws_load.py" \
  --ws "ws://127.0.0.1:$HTTP_PORT/api/v1/ws" \
  --role "alice=@$ACC_DIR/alice1.token" --role "bob=@$ACC_DIR/bob1.token" --role "carol=@$ACC_DIR/carol1.token" \
	  --uid "alice=${ALICE_UID:-81001}" --uid "bob=${BOB_UID:-81002}" --uid "carol=${CAROL_UID:-81003}" \
	  --did "alice=88011" --did "bob=88012" --did "carol=88013" \
  --peers "alice=bob,carol" --peers "bob=alice" --peers "carol=alice" \
  ${GID:+--gid "$GID"} \
  --interval 5 --duration "$T_END" --out "$TRAFFIC" &
LOAD_PID=$!
say "traffic started pid=$LOAD_PID gid=$GID"

sleep "$T_PG_STOP"
T0=$(now_ms); say "PG STOP (docker stop $PG_CONTAINER)"
docker stop "$PG_CONTAINER" >/dev/null

sleep $((T_VM_RESTART - T_PG_STOP))
say "SCENARIO C: backend VM restart begins"
backend_stop
sleep 5
backend_start
# 停库窗内 cache_sync 卡 recovering（权威不可达）→ readiness=degraded →
# readyz=503 是如实状态；本门只验证「boot 成功、listener 在位」。
backend_http_up() {
  local code
  code=$(curl -sS -o /dev/null -w '%{http_code}' -m 3 "http://127.0.0.1:$HTTP_PORT/readyz" 2>/dev/null || echo 000)
  [[ "$code" == "200" || "$code" == "503" ]]
}
deadline=$((SECONDS + 180))
until backend_http_up; do
  (( SECONDS < deadline )) || { say "FATAL: backend not listening after VM restart"; exit 3; }
  sleep 3
done
say "SCENARIO C: backend boot ok (listener up; readyz=degraded expected during outage)"

sleep $((T_JOURNAL_RESTART - T_VM_RESTART))
say "SCENARIO B: journal application-level restart (WAL replay)"
escript "$HERE/journal_restart.escript" "$NODE_NAME" "$CTL_COOKIE" restart \
  > "$EVD/journal-restart.out" 2>&1 || say "journal restart escript rc=$?"
tail -5 "$EVD/journal-restart.out" >> "$TIMELINE" || true

sleep $((T_PG_START - T_JOURNAL_RESTART))
T1=$(now_ms)
say "PG START (outage duration: $(( (T1 - T0) / 1000 ))s)"
docker start "$PG_CONTAINER" >/dev/null

sleep $((T_END - T_PG_START))
say "waiting traffic drain window to finish..."
wait "$LOAD_PID" || true
say "traffic finished; final stats above"

"$ACC_DIR/rel/imboy/bin/imboy" rpc imboy_journal_cluster status > "$EVD/journal-status-after.txt" 2>&1 || true
say "journal status saved"

python3 - "$TRAFFIC" > "$EVD/reconcile-quick.txt" <<'PYEOF'
import json, sys, collections
sent, acked, recv = set(), set(), collections.defaultdict(list)
for line in open(sys.argv[1]):
    try: r = json.loads(line)
    except Exception: continue
    f = r.get("frame") or {}
    if r.get("dir") == "send" and f.get("type") in ("C2C", "C2G") and f.get("id"):
        sent.add(f["id"])
    if r.get("dir") == "recv" and "SERVER_ACK" in str(f.get("type", "")):
        for k in ("id", "msg_id", "msgid"):
            if f.get(k): acked.add(str(f[k]))
    if r.get("dir") == "recv" and f.get("type") in ("C2C", "C2G") and f.get("id"):
        recv[str(f["id"])].append(r.get("role"))
dups = {k: v for k, v in recv.items() if len(v) > 1}
print(f"sent={len(sent)} server_acked_ids={len(acked)} received_ids={len(recv)}")
print(f"missing_delivery(server_acked_but_never_received)={len(acked - set(recv))}")
for x in list(acked - set(recv))[:10]: print("  MISSING", x)
print(f"duplicate_delivery={len(dups)}")
for k, v in list(dups.items())[:10]: print("  DUP", k, v)
PYEOF
cat "$EVD/reconcile-quick.txt" | tee -a "$TIMELINE"
say "window B+C complete; evidence at $EVD"
