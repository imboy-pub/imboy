#!/usr/bin/env bash
# Elvis ratchet v2 regression: path+rule+count, parser fail-closed, retry and ratchet.
set -euo pipefail
ROOT="$(cd "$(dirname "$0")/../../.." && pwd)"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT
CLASSIFIER="$ROOT/.qa/classify.sh"
cat > "$TMP/baseline" <<'BASE'
src/a.erl	no_throw	2
src/a.erl	dont_repeat_yourself	1
BASE
cat > "$TMP/same.log" <<'LOG'
# src/a.erl [FAIL]
  - no_throw (https://hexdocs.pm/elvis_core/no_throw.html)
    - At line 10, column 2, avoidable throw.
    - At line 20, column 2, avoidable throw.
  - dont_repeat_yourself (https://hexdocs.pm/elvis_core/dont_repeat_yourself.html)
    - duplicate structure at (30, 5), (40, 5).
LOG
check() {
  local rc="$1" pattern="$2"; shift 2
  local got=0
  "$@" > "$TMP/out" 2>&1 || got=$?
  if [ "$got" -ne "$rc" ] || ! grep -qE "$pattern" "$TMP/out"; then
    cat "$TMP/out"; echo "FAIL expected rc=$rc pattern=$pattern got=$got"; exit 1
  fi
}
check 0 'NEW=0 KNOWN=3 FIXED=0 .*VERDICT=PASS' bash "$CLASSIFIER" elvis "$TMP/same.log" --baseline "$TMP/baseline"
sed '/dont_repeat_yourself/,$d' "$TMP/same.log" > "$TMP/new-rule.log"
cat >> "$TMP/new-rule.log" <<'LOG'
  - no_deep_nesting (https://hexdocs.pm/elvis_core/no_deep_nesting.html)
    - At line 50, column 2, nested expression.
LOG
check 1 'NEW=1 KNOWN=2 FIXED=1 .*VERDICT=NEW_FAILURE' bash "$CLASSIFIER" elvis "$TMP/new-rule.log" --baseline "$TMP/baseline"
sed 's/At line 20/At line 21/' "$TMP/same.log" | sed '/At line 10/a\    - At line 22, column 2, avoidable throw.' > "$TMP/new-count.log"
check 1 'NEW=1 KNOWN=3 FIXED=0 .*VERDICT=NEW_FAILURE' bash "$CLASSIFIER" elvis "$TMP/new-count.log" --baseline "$TMP/baseline"
sed '/At line 20/d' "$TMP/same.log" > "$TMP/fixed.log"
check 0 'NEW=0 KNOWN=2 FIXED=1 .*VERDICT=RATCHET' bash "$CLASSIFIER" elvis "$TMP/fixed.log" --baseline "$TMP/baseline"
printf '# src/new.erl [FAIL]\n  - no_throw (https://hexdocs.pm/elvis_core/no_throw.html)\n    - At line 1, column 1, avoidable throw.\n' > "$TMP/new-file.log"
check 1 'NEW=1 .*VERDICT=NEW_FAILURE' bash "$CLASSIFIER" elvis "$TMP/new-file.log" --baseline "$TMP/baseline"
printf '# src/a.erl [FAIL]\n    - malformed finding without rule\n' > "$TMP/bad.log"
check 3 'VERDICT=PARSE_ERROR' bash "$CLASSIFIER" elvis "$TMP/bad.log" --baseline "$TMP/baseline"
printf 'No space left on device\n' > "$TMP/infra.log"
check 0 'VERDICT=INFRA_FAILURE' bash "$CLASSIFIER" elvis "$TMP/infra.log" --baseline "$TMP/baseline" --gate-rc 2
printf 'unexpected crash\n' > "$TMP/crash.log"
check 3 'VERDICT=PARSE_ERROR' bash "$CLASSIFIER" elvis "$TMP/crash.log" --baseline "$TMP/baseline" --gate-rc 2
echo "PASS: Elvis ratchet v2 regression"
