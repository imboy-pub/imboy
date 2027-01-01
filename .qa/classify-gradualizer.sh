#!/usr/bin/env bash
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
BASELINE="$ROOT/.qa/gradualizer-findings.json"
LOG="";GATE_RC=0;GH_OUTPUT=""
[ "${1:-}" = gradualizer ] || exit 2;shift
while [ $# -gt 0 ]; do
  case "$1" in
    --baseline) BASELINE="${2:?}";shift;;
    --gate-rc) GATE_RC="${2:?}";shift;;
    --gh-output) GH_OUTPUT="${2:?}";shift;;
    --flaky-passed) ;; # no diagnostic waiver; verify matching raw attempt below
    --emit-known|--known) echo 'Gradualizer finding baseline requires explicit reviewed canonical evidence; legacy enrollment disabled' >&2;exit 2;;
    *) if [ -z "$LOG" ] && [ -f "$1" ];then LOG="$1";else echo 'invalid Gradualizer classifier input' >&2;exit 2;fi;;
  esac
  shift
done
[ -n "$LOG" ] || exit 2
args=(classify --repo "$ROOT" --audit-dir "${LOG}.gradualizer" --log "$LOG" --baseline "$BASELINE" --gate-rc "$GATE_RC")
[ -z "$GH_OUTPUT" ] || args+=(--gh-output "$GH_OUTPUT")
exec python3 -B "$ROOT/.qa/gradualizer-findings.py" "${args[@]}"
