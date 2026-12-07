#!/usr/bin/env bash
# Elvis ratchet v2: exact per-file, per-rule finding counts.
# The old known-failures.yaml Elvis path list is retained as historical context only.
set -euo pipefail
ROOT="$(cd "$(dirname "$BASH_SOURCE")/.." && pwd)"
BASELINE="$ROOT/.qa/elvis-baseline.tsv"
LOG=""
GATE=""
GATE_RC=0
FLAKY=0
EMIT=0
GH_OUTPUT=/dev/null
usage(){ echo "usage: classify-elvis.sh elvis LOG [--baseline FILE] [--gate-rc N] [--flaky-passed] [--gh-output FILE] [--emit-known]"; exit 2; }
while [ $# -gt 0 ]; do
  case "$1" in
    elvis) GATE=elvis ;;
    --baseline) BASELINE="$2"; shift ;;
    --known) shift ;; # accepted for compatibility; Elvis now uses its dedicated finding-count baseline
    --gate-rc) GATE_RC="$2"; shift ;;
    --flaky-passed) FLAKY=1 ;;
    --gh-output) GH_OUTPUT="$2"; shift ;;
    --emit-known) EMIT=1 ;;
    -h|--help) usage ;;
    *) if [ -z "$LOG" ] && [ -f "$1" ]; then LOG="$1"; else echo "ERROR: unknown argument or missing log: $1" >&2; usage; fi ;;
  esac
  shift
done
[ -n "$GATE" ] && [ -n "$LOG" ] && [ -f "$LOG" ] || usage
[ -f "$BASELINE" ] || { echo "ERROR: Elvis baseline missing: $BASELINE" >&2; exit 2; }
TMPROOT="${TMPDIR:-/tmp}"
TMP="$(mktemp -d "$TMPROOT/elvis-ratchet.XXXXXX")"
trap 'rm -rf "$TMP"' EXIT
CLEAN="$TMP/clean.log"
CURRENT="$TMP/current.tsv"
sed -E $'s/\x1B\[[0-9;]*m//g' "$LOG" | sed -E 's/^[0-9]{4}-[0-9]{2}-[0-9]{2}T[^ ]+Z //' > "$CLEAN"

# Parse every FAIL block into path/rule/count. Unknown or malformed finding rows fail closed.
if ! awk '
  /^# / && /\[FAIL\]$/ {
    path=$0; sub(/^# /,"",path); sub(/ \[FAIL\]$/,"",path);
    if (path == "" || seen_file[path]++) bad=1;
    current_files[path]=1; rule=""; next
  }
  /^  - [a-z][a-z0-9_]* \(https:\/\/hexdocs\.pm\/elvis_core\// {
    if (path == "") { bad=1; next }
    rule=$2; current_rules[path SUBSEP rule]=1; next
  }
  /^    - / {
    if (path == "" || rule == "") { bad=1; next }
    count[path SUBSEP rule]++; next
  }
  END {
    for (k in current_rules) {
      split(k,a,SUBSEP);
      if (count[k] < 1) bad=1;
      else printf "%s\t%s\t%d\n", a[1],a[2],count[k];
    }
    if (bad) exit 3;
  }
' "$CLEAN" | LC_ALL=C sort -t "$(printf '\t')" -k1,1 -k2,2 > "$CURRENT"; then
  echo "QA_CLASSIFY gate=elvis NEW=0 KNOWN=0 FIXED=0 FLAKY=0 INFRA=0 VERDICT=PARSE_ERROR" | tee -a "$GH_OUTPUT"
  echo "ERROR: Elvis output format drift or malformed finding block; refusing to classify" >&2
  exit 3
fi
file_headers="$(grep -cE '^# .* \[FAIL\]$' "$CLEAN" || true)"
parsed_files="$(cut -f1 "$CURRENT" | LC_ALL=C sort -u | grep -c . || true)"
if [ "$file_headers" != "$parsed_files" ]; then
  echo "QA_CLASSIFY gate=elvis NEW=0 KNOWN=0 FIXED=0 FLAKY=0 INFRA=0 VERDICT=PARSE_ERROR" | tee -a "$GH_OUTPUT"
  echo "ERROR: Elvis FAIL blocks=$file_headers parsed files=$parsed_files" >&2
  exit 3
fi
# Validate baseline schema, duplicate keys and positive integer counts.
if ! awk -F '\t' '
  /^#/ || NF==0 {next}
  NF!=3 || $1 !~ /^(src|include)\// || $2 !~ /^[a-z][a-z0-9_]*$/ || $3 !~ /^[1-9][0-9]*$/ {bad=1; next}
  {k=$1 SUBSEP $2; if(seen[k]++) bad=1}
  END {exit bad}
' "$BASELINE"; then
  echo "ERROR: malformed or duplicate rows in $BASELINE" >&2; exit 2
fi
if [ "$EMIT" -eq 1 ]; then
  echo "# path<TAB>rule<TAB>count"
  cat "$CURRENT"
  exit 0
fi
infra_hits="$(grep -cE 'Could not resolve host|Connection reset by peer|No space left on device|has received a shutdown signal|timed out on the runner|Failed to setup toolchain|error: failed to fetch|fatal: unable to access' "$CLEAN" || true)"
current_total="$(awk -F '\t' '{s+=$3} END{print s+0}' "$CURRENT")"
if [ "$GATE_RC" -ne 0 ] && [ "$current_total" -eq 0 ] && [ "$infra_hits" -eq 0 ]; then
  echo "QA_CLASSIFY gate=elvis NEW=0 KNOWN=0 FIXED=0 FLAKY=0 INFRA=0 VERDICT=PARSE_ERROR" | tee -a "$GH_OUTPUT"
  echo "ERROR: Elvis exited $GATE_RC without parseable findings or infrastructure evidence" >&2
  exit 3
fi
if [ "$FLAKY" -eq 1 ] && [ "$current_total" -gt 0 ]; then
  echo "QA_CLASSIFY gate=elvis NEW=0 KNOWN=0 FIXED=0 FLAKY=$current_total INFRA=0 VERDICT=FLAKY" | tee -a "$GH_OUTPUT"
  exit 0
fi
if [ "$current_total" -eq 0 ] && [ "$infra_hits" -gt 0 ]; then
  echo "QA_CLASSIFY gate=elvis NEW=0 KNOWN=0 FIXED=0 FLAKY=0 INFRA=$infra_hits VERDICT=INFRA_FAILURE" | tee -a "$GH_OUTPUT"
  exit 0
fi
awk -F '\t' '
  FNR==NR {if ($0 ~ /^#/ || NF==0) next; base[$1 SUBSEP $2]=$3; next}
  {k=$1 SUBSEP $2; cur[k]=$3; path[k]=$1; rule[k]=$2}
  END {
    for(k in cur) {
      b=base[k]+0; c=cur[k];
      known += (c < b ? c : b);
      if(c>b) {d=c-b; new+=d; printf "NEW\t%s\t%s\t%d\n",path[k],rule[k],d}
      if(c<b) {d=b-c; fixed+=d}
    }
    for(k in base) if(!(k in cur)) fixed += base[k];
    printf "TOTAL\t%d\t%d\t%d\n",new,known,fixed > "/dev/stderr";
  }
' "$BASELINE" "$CURRENT" 2> "$TMP/totals" > "$TMP/new"
read -r _ new_n known_n fixed_n < "$TMP/totals"
if [ "$new_n" -gt 0 ]; then verdict=NEW_FAILURE
elif [ "$fixed_n" -gt 0 ]; then verdict=RATCHET
else verdict=PASS
fi
echo "QA_CLASSIFY gate=elvis NEW=$new_n KNOWN=$known_n FIXED=$fixed_n FLAKY=0 INFRA=0 VERDICT=$verdict" | tee -a "$GH_OUTPUT"
if [ "$new_n" -gt 0 ]; then
  echo "-- NEW (path / rule / additional findings):"
  awk -F '\t' '$1=="NEW" {printf "   %s :: %s +%s\n",$2,$3,$4}' "$TMP/new"
fi
if [ "$fixed_n" -gt 0 ]; then echo "-- FIXED: $fixed_n previously allowed findings disappeared; review and tighten baseline"; fi
[ "$verdict" != NEW_FAILURE ] || exit 1
exit 0
