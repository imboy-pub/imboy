#!/usr/bin/env bash
# 完整轮次执行器：fresh 数据前缀 -> executor 全轮 -> 报告冻结
# 用法: aa_round.sh <round_no> <data_prefix>   例: aa_round.sh 1 r1
set -euo pipefail
ROUND="${1:?round no}"
PREFIX="${2:?prefix rN}"
DATA=/private/tmp/imboy-full-http-api-acceptance/data
RUN_DIR="$DATA/round-$(printf '%03d' "$ROUND")"
HERE="$(cd "$(dirname "$0")" && pwd)"
SHA=$(git -C /private/tmp/imboy-full-http-api-acceptance/imboy rev-parse HEAD)
RUN_ID="fhaa-20261218T1458Z"

# 1) 引导独立数据（幂等；已存在则续）
python3 "$HERE/aa_bootstrap.py" --prefix "$PREFIX" 2>&1 | tail -1

mkdir -p "$RUN_DIR"
export AA_BASE_URL=http://127.0.0.1:25980
export AA_RUN_ID="$RUN_ID"
export AA_CRED_FILE="$DATA/aa_cred.json"
export AA_SHA="$SHA"

# 2) 全轮执行（executor 内部断点续跑）
python3 "$HERE/aa_executor.py" run --round "$ROUND" \
  --catalog "$DATA/CASE_CATALOG.tsv" \
  --routes "$DATA/routes_for_executor.json" \
  --outdir "$RUN_DIR" --sha "$SHA" || true

# 3) 报告冻结
python3 "$HERE/aa_report.py" "$RUN_DIR" "$ROUND" "$DATA/CASE_CATALOG.tsv" "$DATA/ops_denominator.json"
echo "ROUND $ROUND DONE -> $RUN_DIR"
