#!/usr/bin/env bash
# pg30acc run_window_a.sh — 场景 A：真实 ≥1800s 连续停库（s2c_pg30.py 引擎）。
#
# 前置: bootstrap_stack.sh up（栈健康、PG 运行中）、三对 C2C + 群 c2g 已 cutover、
#        venv 已装 websockets+psycopg。
# 用法:
#   bash run_window_a.sh preflight   # --preflight-only 只读预检（不写夹具/不停库）
#   bash run_window_a.sh run         # 正式窗口：warmup→docker stop 15s 硬停→1800s 实测→恢复+对账
#   bash run_window_a.sh sidecar <duration>   # ws_load 侧车（C2C/C2G 持续流量证据）
#
# 产物: $ACC_DIR/evidence/window-a-<ts>/{preflight.jsonl,engine.jsonl,sidecar.jsonl}
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_ROOT="$(cd "$HERE/../../../.." && pwd)"
ACC_DIR="${ACC_DIR:-/private/tmp/imboy-rel30-acc}"
PG_CONTAINER="${PG_CONTAINER:-imboy-rel30-acc-pg18}"
HTTP_PORT="${HTTP_PORT:-19381}"

set -a; . "$ACC_DIR/acc.env"; set +a
PG_USER="${PG_USER:-imboy_user}"
PG_DB="${PG_DB:-imboy_v1}"
PY_BIN="$ACC_DIR/venv/bin/python"
EVD="$ACC_DIR/evidence/window-a-$(date -u +%Y%m%dT%H%M%SZ)"
mkdir -p "$EVD"

# 引擎要求的 env：五设备身份 + 专用群 + 容器全 id + 三仓候选 SHA
ALICE_DID=88011 BOB_DID=88012 CAROL_DID=88013 ALICE2_DID=88021 BOB2_DID=88022
export ALICE_UID="${ALICE_UID:-81001}" ALICE_DID ALICE_TOKEN="$(cat "$ACC_DIR/alice1.token")"
export ALICE2_UID="${ALICE_UID:-81001}" ALICE2_DID ALICE2_TOKEN="$(cat "$ACC_DIR/alice2.token")"
export BOB_UID="${BOB_UID:-81002}" BOB_DID BOB_TOKEN="$(cat "$ACC_DIR/bob1.token")"
export BOB2_UID="${BOB_UID:-81002}" BOB2_DID BOB2_TOKEN="$(cat "$ACC_DIR/bob2.token")"
export CAROL_UID="${CAROL_UID:-81003}" CAROL_DID CAROL_TOKEN="$(cat "$ACC_DIR/carol1.token")"
export TEST_GID="$(cat "$ACC_DIR/test_gid")"
export TEST_PG_CONTAINER="$PG_CONTAINER"
export TEST_PG_CONTAINER_ID="$(docker inspect --format '{{.Id}}' "$PG_CONTAINER")"
export BACKEND_SHA="$(git -C "$REPO_ROOT" rev-parse HEAD)"
export JOURNAL_SHA="$(git -C /private/tmp/imboy-journal-rel30 rev-parse HEAD)"
export FLUTTER_SHA="${FLUTTER_SHA:-afeeb327d77f3e2c3bcf8ac6d30dfe51c3595176}"
export PGHOST=127.0.0.1 PGPORT="$PG_PORT" PGDATABASE="$PG_DB" PGUSER="$PG_USER" PGPASSWORD="$PG_PASSWORD"

WS_URL="ws://127.0.0.1:$HTTP_PORT/api/v1/ws"

case "${1:-run}" in
  preflight)
    "$PY_BIN" "$REPO_ROOT/test/acceptance/delivery/s2c/s2c_pg30.py" \
      --ws "$WS_URL" --pg-container "$PG_CONTAINER" --preflight-only \
      2>&1 | tee "$EVD/preflight.jsonl"
    ;;
  run)
    "$PY_BIN" "$REPO_ROOT/test/acceptance/delivery/s2c/s2c_pg30.py" \
      --ws "$WS_URL" --pg-container "$PG_CONTAINER" \
      2>&1 | tee "$EVD/engine.jsonl"
    ;;
  sidecar)
    DUR="${2:-2100}"
    "$PY_BIN" "$HERE/ws_load.py" \
      --ws "$WS_URL" \
      --role "alice=@$ACC_DIR/alice2.token" --role "bob=@$ACC_DIR/bob2.token" --role "carol=@$ACC_DIR/carol2.token" \
      --uid "alice=${ALICE_UID:-81001}" --uid "bob=${BOB_UID:-81002}" --uid "carol=${CAROL_UID:-81003}" \
      --did "alice=88021" --did "bob=88022" --did "carol=88023" \
      --peers "alice=bob,carol" --peers "bob=alice" --peers "carol=alice" \
      --gid "$TEST_GID" --interval 5 --duration "$DUR" --out "$EVD/sidecar.jsonl"
    ;;
  *) echo "usage: run_window_a.sh {preflight|run|sidecar [dur]}" >&2; exit 2 ;;
esac
