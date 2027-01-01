#!/usr/bin/env bash
# =============================================================================
# nightly-gate.sh — nightly.yml 慢门 job 的统一包装（P4-Q1 / Golden Gates §6.1）
#
# 职责（每个慢门 job 调一行，替代在 workflow 里内联重复 retry/classify 逻辑）：
#   1. 执行 gate 命令，输出 tee 落盘（含 ANSI 原样保存，classify 自行清洗）
#   2. 除 full-eunit 外，失败 -> step 级 retry 一次（FLAKY 判定的唯一实现形态：
#      re-run 整 job 无法自动判 flaky，必须 step 内重试）
#      retry 过 -> 首跑失败全计 FLAKY（不阻断）；retry 仍败 -> 用 retry 日志分类
#   3. 调 .qa/classify.sh 出五分类（NEW/KNOWN/FIXED/FLAKY/INFRA）
#   4. 机器行 + NEW 明细写入 $GITHUB_OUTPUT（qa-issue job 汇总用；本地运行时忽略）
#
# 退出码（= job 红/绿）：
#   NEW_FAILURE / PARSE_ERROR -> 非零（阻断）；KNOWN 存量 / FLAKY / RATCHET / PASS -> 0
#   full-eunit 另强制 raw exit=0、完整成功汇总、零失败/跳过/中断；分类不能豁免。
#
# 用法: nightly-gate.sh GATE LOGFILE -- <gate 命令...>
#   例: nightly-gate.sh full-eunit eunit-full.log -- make eunit EUNIT_ERL_OPTS=...
# =============================================================================
set -uo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
CLASSIFY="${REPO_ROOT}/.qa/classify.sh"

if [ $# -lt 3 ] || [ "$3" != "--" ]; then
  echo "用法: $0 GATE LOGFILE -- <gate 命令...>" >&2
  exit 2
fi
GATE="$1"
LOGFILE="$2"
shift 3

run_gate() {  # run_gate <logfile> <cmd...>；退出码 = gate 命令退出码（pipefail 保护）
  local logfile="$1"; shift
  local rc=0
  [ "$GATE" != dialyze ] || rm -f dialyze-last.log "${logfile}.raw"
  local statuses
  if [ "$GATE" = gradualizer ]; then
    # One immutable snapshot per attempt; retry may never reuse first raw logs.
    GRADUALIZER_AUDIT_DIR="${logfile}.gradualizer" "$@" 2>&1 | tee "$logfile"
    statuses=("${PIPESTATUS[@]}")
  else
    "$@" 2>&1 | tee "$logfile"
    statuses=("${PIPESTATUS[@]}")
  fi
  rc=${statuses[0]}
  if [ "${statuses[1]}" -ne 0 ]; then return 3; fi
  if [ "$GATE" = dialyze ] && [ -f dialyze-last.log ]; then
    cp dialyze-last.log "${logfile}.raw" || return 3
  fi
  return "$rc"
}

emit_outputs() {  # emit_outputs <classify 机器行> <NEW 明细块>；本地无 GITHUB_OUTPUT 时静默
  local summary="$1" new_items="$2"
  if [ -n "${GITHUB_OUTPUT:-}" ]; then
    {
      printf 'summary=%s\n' "$summary"
      printf 'new_items<<QA_EOF\n%s\nQA_EOF\n' "$new_items"
    } >> "$GITHUB_OUTPUT"
  fi
}

capture_classify() {  # capture_classify <logfile> [额外 classify 参数...]；透传 classify 退出码
  local log="$1"; shift
  local out rc=0
  out="$("$CLASSIFY" "$GATE" "$log" --gate-rc 0 "$@" 2>&1)" || rc=$?
  printf '%s\n' "$out"
  local summary new_items
  summary="$(printf '%s\n' "$out" | grep '^QA_CLASSIFY ' | head -1)"
  new_items="$(printf '%s\n' "$out" | sed -n '/^-- NEW/,/^-- /p' | sed '1d;/^-- /,$d')"
  emit_outputs "$summary" "$new_items"
  return "$rc"
}

# Business assertions cannot be waived by known-failure or flaky classification.
# Run full EUnit once here; the final acceptance recorder owns its two rounds.
if [ "$GATE" = full-eunit ]; then
  run_gate "$LOGFILE" "$@"
  raw_rc=$?
  capture_classify "$LOGFILE" --gate-rc "$raw_rc"
  classify_rc=$?
  [ "$raw_rc" -eq 0 ] || exit "$raw_rc"
  python3 - "$LOGFILE" <<'PY_CHECK'
import re
import sys
from pathlib import Path
raw = Path(sys.argv[1]).read_text()
complete = re.search(r"All [1-9][0-9]* tests passed\.", raw)
bad = re.search(r"\*failed\*|\*timed out\*|One or more tests were cancelled|There were no tests to run|Failed:\s*[1-9]|Skipped:\s*[1-9]|SIG(?:TERM|INT) received - shutting down|ABORTED_BY_RESOURCE_GUARD=1|NOT_A_COMPLETE_FULL_RESULT|make(?:\[\d+\])?: \*\*\*|tests? aborted", raw, re.I)
if not complete or bad:
    sys.exit("full EUnit missing success summary or contains failure/skip/cancel")
PY_CHECK
  summary_rc=$?
  [ "$summary_rc" -eq 0 ] || exit "$summary_rc"
  exit "$classify_rc"
fi

# --- 首跑 ----------------------------------------------------------------------
run_gate "$LOGFILE" "$@"
rc1=$?

if [ "$rc1" -eq 0 ]; then
  echo "== nightly-gate: gate 一次通过 (rc=0)"
  capture_classify "$LOGFILE"
  exit $?
fi

echo "== nightly-gate: 首跑失败 (rc=${rc1})，step 级 retry 一次（FLAKY 判定）..."
RETRY_LOG="${LOGFILE}.retry"
run_gate "$RETRY_LOG" "$@"
rc2=$?

if [ "$rc2" -eq 0 ]; then
  echo "== nightly-gate: retry rc=0 -> 校验结果后分类首跑失败"
  if [ "$GATE" = gradualizer ]; then
    # Budget/tool failures and findings must not be waived by a retry rc=0.
    # Classify the matching retry for evidence, then preserve the first red result.
    "$CLASSIFY" "$GATE" "$RETRY_LOG" --gate-rc "$rc2" || true
    capture_classify "$LOGFILE" --gate-rc "$rc1"
    exit $?
  fi
  if [ "$GATE" = dialyze ]; then
    # rc=0 alone is insufficient: validate retry frame before declaring flaky.
    retry_check="$("$CLASSIFY" "$GATE" "$RETRY_LOG" --gate-rc 0 2>&1)"
    retry_class_rc=$?
    if [ "$retry_class_rc" -ne 0 ] || ! printf '%s\n' "$retry_check" | grep -qE 'VERDICT=(PASS|RATCHET)$'; then
      capture_classify "$RETRY_LOG" --gate-rc 0
      exit 3
    fi
  fi
  capture_classify "$LOGFILE" --gate-rc "$rc1" --flaky-passed
  exit $?
fi

echo "== nightly-gate: retry 仍失败 (rc=${rc2}) -> 用 retry 日志做 NEW/KNOWN/FIXED 分类"
classified="$(capture_classify "$RETRY_LOG" --gate-rc "$rc2")"
class_rc=$?
printf '%s\n' "$classified"
# Classification is diagnostic: an infrastructure failure is never a green job.
if [ "$class_rc" -eq 0 ] && { [ "$GATE" = dialyze ] || printf '%s\n' "$classified" | grep -q 'VERDICT=INFRA_FAILURE'; }; then
  exit "$rc2"
fi
exit "$class_rc"
