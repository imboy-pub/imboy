#!/usr/bin/env bash
# PG30 V5.2 S9 验收工具负对照（5 项，必须全部 FAIL 且触发指定失败条件）。
# 使用 negative_control 压缩档（仅工具自检，不作为产品验收/长窗证据）。
# 环境变量：PY（python 解释器，需 websockets+psycopg）、EV_DIR（输出目录）、
#           PG30V52_CONTAINER_ID（本车道 PG 容器全 ID，强制校验）。
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PY="${PY:-python3}"
EV_DIR="${EV_DIR:?required fresh evidence directory}"
CONTAINER="${PG30V52_CONTAINER:?required fixture name}"
CID="${PG30V52_CONTAINER_ID:?required verified full container ID}"
EXTRA=("$@")
NODE="${PG30V52_NODE:-a5reky@127.0.0.1}"
RUN_SUFFIX="${PG30V52_NEG_SUFFIX:-$(date -u +%H%M%S)}"
mkdir "$EV_DIR"

run_case() {
  local name="$1" fault="$2" proj_timeout="${3:-30}"
  local rd="$EV_DIR/$name"
  set +e
  "$PY" -B "$HERE/pg30v52_controller.py" run ${EXTRA[@]+"${EXTRA[@]}"} \
    --profile negative_control --run-id "neg-$name-$RUN_SUFFIX" --run-dir "$rd" \
    --node "$NODE" --pg-container "$CONTAINER" --pg-container-id "$CID" \
    --fault "$fault" --projection-timeout-s "$proj_timeout" \
    > "$EV_DIR/$name.controller.out" 2>&1
  local rc=$?
  set -e
  printf '%s\t%s\t%s\n' "$name" "$fault" "$rc" >> "$EV_DIR/rc.tsv"
  echo "$name fault=$fault rc=$rc"
}

: > "$EV_DIR/rc.tsv"
run_case omit_sender 'omit-sender:alice'
run_case drop_family 'drop-family:c2g'
run_case drop_recipient_frames 'drop-recipient-frames:bob'
run_case wrong_checkpoint 'wrong-checkpoint' 4
run_case skip_sends 'skip-sends'

"$PY" -B "$HERE/pg30v52_negative_summary.py" "$EV_DIR"
