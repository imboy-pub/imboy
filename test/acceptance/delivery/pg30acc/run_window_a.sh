#!/usr/bin/env bash
# pg30acc run_window_a.sh — 场景 A：真实 ≥1800s 连续停库（s2c_pg30.py 引擎）。
#
# 前置: bootstrap_stack.sh up（栈健康、PG 运行中）、三对 C2C + 群 c2g 已 cutover、
#        venv 已装 websockets+psycopg；六个 token 未过期（过期用 mint_token.escript 重签）。
# 用法:
#   bash run_window_a.sh preflight    # --preflight-only 只读预检（不写夹具/不停库）
#   bash run_window_a.sh reset-inbox  # 清空三个合成用户的 S2C 收件箱与设备确认标记（引擎要求收件箱为空，可重复跑）
#   bash run_window_a.sh seed         # 预置「陈旧」C2C 每 peer 租约（alice1→bob）：其墙 = 签发+TTL，落在停库窗口内
#   bash run_window_a.sh run          # 正式窗口：reset-inbox→warmup→docker stop 15s 硬停→1800s 实测→恢复+对账
#   bash run_window_a.sh sidecar [duration=2100] [heartbeat_s=60]
#                                     # 侧车两进程：alice2/carol2 发应用层心跳（真实客户端 60s）；
#                                     # bob2 不发心跳（C2G 发送侧惰性续签的观测点）
#   bash run_window_a.sh legs <engine.jsonl>  # 对已结束的一跑单独补跑设备侧腿（引擎在该段之前中止时）
#   bash run_window_a.sh pull-probe [ROLE]    # 只读对照：旧式（无游标）离线补拉 vs 游标补拉（GAPS G15）；
#                                             # 带 ROLE 时先清空该角色待补 C2C 再对照一次
#   bash run_window_a.sh webhook-probe         # 停库实测 webhook 入站：未知 token 运行时 404、停库 503、恢复 404
#   bash run_window_a.sh schedule     # 一键时序：seed → 575s → 侧车 → 引擎 → 等全部结束（约 45 分钟）
#
# 系统时钟全程不动；停库时长由引擎的每秒采样实测。
# 产物: $ACC_DIR/evidence/window-a-<ts>/{seed.jsonl,engine.jsonl,sidecar-hb.jsonl,sidecar-nohb.jsonl,schedule.log}
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_ROOT="$(cd "$HERE/../../../.." && pwd)"
ACC_DIR="${ACC_DIR:-/private/tmp/imboy-rel30-acc}"
PG_CONTAINER="${PG_CONTAINER:-imboy-rel30-acc-pg18}"
HTTP_PORT="${HTTP_PORT:-19381}"

# acc.env 只进环境，不回显（含测试栈密钥）。
set -a; . "$ACC_DIR/acc.env"; set +a
PG_USER="${PG_USER:-imboy_user}"
PG_DB="${PG_DB:-imboy_v1}"
PY_BIN="$ACC_DIR/venv/bin/python"
EVD="$ACC_DIR/evidence/window-a-$(date -u +%Y%m%dT%H%M%SZ)"
mkdir -p "$EVD"

# 只允许操作一次性测试容器（与 s2c_pg30.py 同一规则：自动重启的容器会污染停库证据）。
RESTART_POLICY="$(docker inspect --format '{{.HostConfig.RestartPolicy.Name}}' "$PG_CONTAINER")"
if [[ "$RESTART_POLICY" != "" && "$RESTART_POLICY" != "no" ]]; then
  echo "refuse: $PG_CONTAINER has restart policy '$RESTART_POLICY' (test PG must be --restart no)" >&2
  exit 2
fi
export TEST_PG_CONTAINER="$PG_CONTAINER"
export TEST_PG_CONTAINER_ID="$(docker inspect --format '{{.Id}}' "$PG_CONTAINER")"

# 引擎要求的 env：五设备身份 + 专用群 + 容器全 id + 三仓候选 SHA
ALICE_DID=88011 BOB_DID=88012 CAROL_DID=88013 ALICE2_DID=88021 BOB2_DID=88022 CAROL2_DID=88023
export ALICE_UID="${ALICE_UID:-81001}" ALICE_DID ALICE_TOKEN="$(cat "$ACC_DIR/alice1.token")"
export ALICE2_UID="${ALICE_UID:-81001}" ALICE2_DID ALICE2_TOKEN="$(cat "$ACC_DIR/alice2.token")"
export BOB_UID="${BOB_UID:-81002}" BOB_DID BOB_TOKEN="$(cat "$ACC_DIR/bob1.token")"
export BOB2_UID="${BOB_UID:-81002}" BOB2_DID BOB2_TOKEN="$(cat "$ACC_DIR/bob2.token")"
export CAROL_UID="${CAROL_UID:-81003}" CAROL_DID CAROL_TOKEN="$(cat "$ACC_DIR/carol1.token")"
export TEST_GID="$(cat "$ACC_DIR/test_gid")"
export BACKEND_SHA="$(git -C "$REPO_ROOT" rev-parse HEAD)"
export JOURNAL_SHA="$(git -C /private/tmp/imboy-journal-rel30 rev-parse HEAD)"
export FLUTTER_SHA="${FLUTTER_SHA:-afeeb327d77f3e2c3bcf8ac6d30dfe51c3595176}"
export PGHOST=127.0.0.1 PGPORT="$PG_PORT" PGDATABASE="$PG_DB" PGUSER="$PG_USER" PGPASSWORD="$PG_PASSWORD"

WS_URL="ws://127.0.0.1:$HTTP_PORT/api/v1/ws"

# 租约墙诊断/种子脚本的 RPC 环境（节点名与 cookie 同 run_lease_wall_diag.sh 的缺省）。
export ACC_DIR WS_URL HTTP_URL="http://127.0.0.1:$HTTP_PORT"
export PG_CONTAINER_ID="$TEST_PG_CONTAINER_ID"
export ACC_NODE="${NODE_NAME:-imboy-acc@127.0.0.1}" ACC_COOKIE="${CTL_COOKIE:-imboy_rel30acc_cookie}"
export PG30_RPC="$HERE/lease_wall_rpc.escript"

ENGINE="$REPO_ROOT/test/acceptance/delivery/s2c/s2c_pg30.py"
echo "evidence: $EVD"

reset_inbox() {
  # 引擎前置：三个合成用户的 S2C 收件箱必须为空。只动这一个一次性容器里的合成租户。
  "$PY_BIN" - <<'PY' 2>&1 | tee "$EVD/inbox-reset.jsonl"
import json, os
import psycopg
uids = [int(os.environ[k]) for k in ("ALICE_UID", "BOB_UID", "CAROL_UID")]
with psycopg.connect() as conn, conn.transaction():
    inbox = conn.execute("DELETE FROM public.msg_s2c WHERE to_id = ANY(%s)", (uids,)).rowcount
    marks = conn.execute(
        "DELETE FROM public.msg_delivery WHERE to_uid = ANY(%s) AND msg_kind = 's2c'", (uids,)
    ).rowcount
print(json.dumps({"event": "inbox_reset", "uids": uids,
                  "msg_s2c_deleted": inbox, "msg_delivery_deleted": marks}))
PY
}

# 子壳里跑引擎：退出码原样交给调用方，函数内不切换 set -e（在函数体里重开 -e 会让
# schedule 的非零退出直接终止整个脚本）。
run_engine() (
  if [[ "${SKIP_INBOX_RESET:-0}" != "1" ]]; then reset_inbox; fi
  "$PY_BIN" "$ENGINE" --ws "$WS_URL" --pg-container "$PG_CONTAINER" 2>&1 | tee "$EVD/engine.jsonl"
  rc=${PIPESTATUS[0]}
  echo "engine rc=$rc"
  exit "$rc"
)

do_seed() {
  # 种子失败即中止：没有陈旧租约，后面的波次就测不到 C2C 每 peer 租约的墙。
  "$PY_BIN" "$HERE/lease_wall_diag.py" "$EVD" seed > "$EVD/seed.log" 2>&1 \
    || { echo "seed failed (see $EVD/seed.log)" >&2; exit 3; }
  mv "$EVD/diag.jsonl" "$EVD/seed.jsonl"
  grep -E '"event": "(seed_|rpc_env|connected)' "$EVD/seed.jsonl" | cut -c1-400
}

run_sidecars() {
  local dur="$1" hb="$2" rc=0
  # 每个进程都要带全三个 uid：ws_load 用 uid 表把 peer 名解析成 to，缺项会把名字原样
  # 发出去（服务端 list_to_float badarg → WS 兜底回 invalid_json）。
  local uids=(--uid "alice=${ALICE_UID:-81001}" --uid "bob=${BOB_UID:-81002}" --uid "carol=${CAROL_UID:-81003}")
  # 侧车必须先于引擎的停库连上：停库后新连接拿不到 PG 背书的签发。
  "$PY_BIN" "$HERE/ws_load.py" --ws "$WS_URL" \
    --role "alice=@$ACC_DIR/alice2.token" --role "carol=@$ACC_DIR/carol2.token" \
    "${uids[@]}" \
    --did "alice=88021" --did "carol=88023" \
    --peers "alice=bob,carol" --peers "carol=alice" \
    --heartbeat "$hb" --interval 5 --duration "$dur" --out "$EVD/sidecar-hb.jsonl" > "$EVD/sidecar-hb.log" 2>&1 &
  local hb_pid=$!
  "$PY_BIN" "$HERE/ws_load.py" --ws "$WS_URL" \
    --role "bob=@$ACC_DIR/bob2.token" "${uids[@]}" --did "bob=88022" \
    --peers "bob=alice" --gid "$TEST_GID" \
    --interval 5 --duration "$dur" --out "$EVD/sidecar-nohb.jsonl" > "$EVD/sidecar-nohb.log" 2>&1 &
  local nohb_pid=$!
  trap 'kill "$hb_pid" "$nohb_pid" 2>/dev/null || true' INT TERM
  wait "$hb_pid" || rc=$?
  wait "$nohb_pid" || rc=$?
  trap - INT TERM
  echo "sidecars rc=$rc"
  return $rc
}

stamp() { date -u +%Y-%m-%dT%H:%M:%SZ; }

case "${1:-run}" in
  preflight)
    "$PY_BIN" "$ENGINE" --ws "$WS_URL" --pg-container "$PG_CONTAINER" --preflight-only \
      2>&1 | tee "$EVD/preflight.jsonl"
    ;;
  reset-inbox) reset_inbox ;;
  # 引擎在设备侧腿之前中止时，对那一跑的状态单独补跑设备侧腿（只 ACK，不动夹具）。
  legs)
    [[ -n "${2:-}" && -f "$2" ]] || { echo "usage: run_window_a.sh legs <engine.jsonl>" >&2; exit 2; }
    rmdir "$EVD"
    EVD="$ACC_DIR/evidence/device-legs-$(date -u +%Y%m%dT%H%M%SZ)"
    mkdir -p "$EVD"
    echo "evidence: $EVD"
    TEST_WS_URL="$WS_URL" "$PY_BIN" "$HERE/../s2c/scenario_a_device_legs.py" "$2" "$EVD"
    ;;
  # 只读对照：旧式（无游标）离线补拉 vs 游标补拉（GAPS G15 的证据）。
  # 可选第二参数 ROLE：用公开 offline_ack 清空该角色待补的 C2C 后再对照一次（唯一的写步骤）。
  pull-probe)
    rmdir "$EVD"
    EVD="$ACC_DIR/evidence/legacy-pull-probe-$(date -u +%Y%m%dT%H%M%SZ)"
    mkdir -p "$EVD"
    echo "evidence: $EVD"
    if [[ -n "${2:-}" ]]; then
      "$PY_BIN" "$HERE/legacy_offline_pull_probe.py" "$EVD" --ack-pending "$2"
    else
      "$PY_BIN" "$HERE/legacy_offline_pull_probe.py" "$EVD"
    fi
    ;;
  # 停库实测 webhook 入站语义（GAPS/审计 D2 修复 7164b9d49）：短停 PG 约 20 秒，自动恢复。
  webhook-probe)
    rmdir "$EVD"
    EVD="$ACC_DIR/evidence/webhook-outage-probe-$(date -u +%Y%m%dT%H%M%SZ)"
    mkdir -p "$EVD"
    echo "evidence: $EVD"
    "$PY_BIN" "$HERE/webhook_outage_probe.py" "$EVD"
    ;;
  seed) do_seed ;;
  run) run_engine ;;
  sidecar) run_sidecars "${2:-2100}" "${3:-60}" ;;
  schedule)
    # 种子后的等待：让种子租约的墙（种子+1800s）落在停库的第二波（+900s）之后、第三波（+1710s）之前。
    SEED_LEAD="${SEED_LEAD:-575}"
    echo "$(stamp) seed" | tee -a "$EVD/schedule.log"
    do_seed
    seeded_at="$(date +%s)"
    wait_s=$((seeded_at + SEED_LEAD - $(date +%s)))
    echo "$(stamp) wait ${wait_s}s before the outage" | tee -a "$EVD/schedule.log"
    sleep "$wait_s"
    echo "$(stamp) sidecars start" | tee -a "$EVD/schedule.log"
    run_sidecars "${SIDECAR_DURATION:-2100}" "${SIDECAR_HEARTBEAT:-60}" >> "$EVD/schedule.log" 2>&1 &
    SIDECAR_PID=$!
    sleep 5
    echo "$(stamp) engine start" | tee -a "$EVD/schedule.log"
    set +e
    # 引擎的逐事件输出已由 run_engine 写进 engine.jsonl；这里只收退出码。
    run_engine > /dev/null
    ENGINE_RC=$?
    # wait 不能放进管道（子壳里等不到本壳的子进程）。
    SIDECAR_RC=0
    wait "$SIDECAR_PID" || SIDECAR_RC=$?
    set -e
    echo "$(stamp) done: engine rc=$ENGINE_RC sidecars rc=$SIDECAR_RC" | tee -a "$EVD/schedule.log"
    ;;
  *) echo "usage: run_window_a.sh {preflight|reset-inbox|legs <engine.jsonl>|pull-probe [ROLE]|webhook-probe|seed|run|sidecar [dur] [heartbeat_s]|schedule}" >&2; exit 2 ;;
esac
