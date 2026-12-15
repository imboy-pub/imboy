#!/usr/bin/env bash
# pg30acc run_lease_wall_diag.sh — 租约墙机制诊断编排（仅隔离验收栈）。
#
# 这些诊断用压缩 TTL / 短停库在几分钟内复现「租约墙」机制，只解释原因，
# **不能替代**场景 A 的真实 1800s 停库证据（run_window_a.sh run）。
#
# 前置: bootstrap_stack.sh up（栈健康、PG 运行中）、venv 已装 websockets+psycopg，
#       $ACC_DIR/alice1.token 与 alice2.token 未过期（过期用 mint_token.escript 重签）。
# 用法:
#   bash run_lease_wall_diag.sh compressed [ttl=120]  # 压缩 TTL：同 token 新连接复用旧租约 →
#                                                     # C2C 被拒而 C2G 仍接受 → 心跳 1013 → 恢复后惰性重签
#   bash run_lease_wall_diag.sh survival              # L2 条目在 PG 停启前后是否存活并被新连接复用
#   bash run_lease_wall_diag.sh shared                # 同 token 并发第二连接/突然断开是否淘汰共享 L2
#   bash run_lease_wall_diag.sh g11 [ttl=120]       # 无心跳 socket：会话租约过期 C2G 被拒 → PG 恢复后同 socket 首发即续签
#   bash run_lease_wall_diag.sh seed                # 只为场景 A 预置一个「陈旧」C2C 每 peer 租约（不停库、不改 TTL）
#   bash run_lease_wall_diag.sh all [ttl]           # 依次三跑（约 5 分钟）
# 产物: $ACC_DIR/evidence/lease-wall-<mode>-<utc>/{run.log,diag.jsonl}
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
ACC_DIR="${ACC_DIR:-/private/tmp/imboy-rel30-acc}"
PG_CONTAINER="${PG_CONTAINER:-imboy-rel30-acc-pg18}"

# acc.env 只进环境，不回显（含测试栈密钥）。
set -a; . "$ACC_DIR/acc.env"; set +a
export ACC_DIR
export WS_URL="ws://127.0.0.1:${HTTP_PORT:-19381}/api/v1/ws" HTTP_URL="http://127.0.0.1:${HTTP_PORT:-19381}"
export ACC_NODE="${NODE_NAME:-imboy-acc@127.0.0.1}" ACC_COOKIE="${CTL_COOKIE:-imboy_rel30acc_cookie}"

# 只允许操作一次性测试容器（与 s2c_pg30.py 同一规则：自动重启的容器会污染停库证据）。
RESTART_POLICY="$(docker inspect --format '{{.HostConfig.RestartPolicy.Name}}' "$PG_CONTAINER")"
if [[ "$RESTART_POLICY" != "" && "$RESTART_POLICY" != "no" ]]; then
  echo "refuse: $PG_CONTAINER has restart policy '$RESTART_POLICY' (test PG must be --restart no)" >&2
  exit 2
fi
export PG_CONTAINER_ID="$(docker inspect --format '{{.Id}}' "$PG_CONTAINER")"
PY="${PY_BIN:-$ACC_DIR/venv/bin/python}"

run() {
  local mode="$1" script="$2"
  shift 2
  local ev="$ACC_DIR/evidence/lease-wall-$mode-$(date -u +%Y%m%dT%H%M%SZ)"
  mkdir -p "$ev"
  echo "evidence: $ev"
  set +e
  "$PY" "$HERE/$script" "$ev" "$@" > "$ev/run.log" 2>&1
  local rc=$?
  set -e
  if [[ $rc -ne 0 ]]; then
    echo "rc=$rc (see $ev/run.log)" >&2
  fi
  grep -E '"event": "(phase_|l2|reply|closed|pg_|backend_|diag_|restore_|no_reply|connected|c2c_no_ack|a_closed|E_disconnected|g11_|seed_)' \
    "$ev/run.log" | cut -c1-400
}

case "${1:-all}" in
  compressed) run compressed lease_wall_diag.py "${2:-120}" ;;
  survival) run survival l2_survival_diag.py ;;
  shared) run shared shared_token_diag.py ;;
  g11) run g11 lease_wall_diag.py g11 "${2:-120}" ;;
  seed) run seed lease_wall_diag.py seed ;;
  all)
    run survival l2_survival_diag.py
    run shared shared_token_diag.py
    run compressed lease_wall_diag.py "${2:-120}"
    ;;
  *) echo "usage: run_lease_wall_diag.sh {compressed [ttl]|survival|shared|g11 [ttl]|seed|all [ttl]}" >&2; exit 2 ;;
esac
