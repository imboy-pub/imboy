#!/usr/bin/env bash
# PG30 V5.2 S9 短窗口预演（同一控制器/业务探针/对账器；仅压缩调度参数）。
# 默认使用 short_rehearsal 档（停库 95s，实际观测约 90–100s），禁止当作 1800s 长窗证据。
# 环境变量：PY、EV_DIR、PG30V52_CONTAINER_ID、PG30V52_RUN_ID。其余隔离端口、凭据文件、候选等控制器参数可透传。
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PY="${PY:-python3}"
EV_DIR="${EV_DIR:?required fresh evidence directory}"
CONTAINER="${PG30V52_CONTAINER:?required fixture name}"
CID="${PG30V52_CONTAINER_ID:?required verified full container ID}"
NODE="${PG30V52_NODE:-a5reky@127.0.0.1}"
RUN_ID="${PG30V52_RUN_ID:-pg30v52-short-$(date -u +%Y%m%dT%H%M%SZ)}"

exec "$PY" -B "$HERE/pg30v52_controller.py" run "$@" \
  --profile short_rehearsal --run-id "$RUN_ID" --run-dir "$EV_DIR" \
  --node "$NODE" \
  --pg-container "$CONTAINER" --pg-container-id "$CID" \
  --projection-timeout-s "${PG30V52_PROJECTION_TIMEOUT_S:-180}"
