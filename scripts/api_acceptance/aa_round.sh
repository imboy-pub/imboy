#!/usr/bin/env bash
# Run one complete round with credentials and fixtures from an owned environment.
set -euo pipefail

round="${1:?usage: aa_round.sh <round-number> <fixture-directory>}"
fixtures="${2:?fixture directory required}"
: "${AA_BASE_URL:?isolated loopback HTTP endpoint required}"
: "${AA_RUN_ID:?run identifier required}"
: "${AA_CRED_FILE:?credentials for this round required}"

if [[ ! "$round" =~ ^[1-9][0-9]*$ || ! "$AA_BASE_URL" =~ ^http://127\.0\.0\.1:[1-9][0-9]{0,4}$ ]]; then
  echo "Expected a positive round number and an HTTP endpoint on 127.0.0.1" >&2
  exit 2
fi

here="$(cd "$(dirname "$0")" && pwd)"
sha="$(git -C "$here" rev-parse HEAD)"
catalog="$fixtures/CASE_CATALOG.tsv"
routes="$fixtures/routes_for_executor.json"
denominator="$fixtures/ops_denominator.json"
for input in "$catalog" "$routes" "$denominator" "$AA_CRED_FILE"; do
  test -r "$input" || { printf 'Missing input %s\n' "$input" >&2; exit 2; }
done

umask 077
run_dir="$fixtures/round-$(printf '%03d' "$round")"
mkdir "$run_dir"
cp "$catalog" "$routes" "$denominator" "$run_dir/"
printf '%s\n' "$sha" > "$run_dir/candidate.sha"

executor_status=0
python3 "$here/aa_executor.py" run --round "$round" \
  --catalog "$run_dir/CASE_CATALOG.tsv" \
  --routes "$run_dir/routes_for_executor.json" \
  --outdir "$run_dir" --sha "$sha" --fresh || executor_status=$?
printf '%s\n' "$executor_status" > "$run_dir/executor.exit"

report_status=0
python3 "$here/aa_report.py" "$run_dir" "$round" \
  "$run_dir/CASE_CATALOG.tsv" "$run_dir/ops_denominator.json" || report_status=$?
printf '%s\n' "$report_status" > "$run_dir/report.exit"

if (( executor_status != 0 )); then
  exit "$executor_status"
fi
if (( report_status != 0 )); then
  exit "$report_status"
fi

python3 - "$run_dir/summary.json" <<'PYTHON'
import json
import sys
from pathlib import Path

summary = json.loads(Path(sys.argv[1]).read_text())
expected_ops = summary["denominator_ops_total"]
expected_cases = summary["cases_applicable"]
expected_outcomes = {"PASS": expected_cases}
if summary["cases_doc_only"]:
    expected_outcomes["DOC_ONLY_LEDGER"] = summary["cases_doc_only"]
if not (
    expected_ops > 0
    and expected_cases > 0
    and summary["ops_passed"] == summary["ops_attempted"] == expected_ops
    and summary["cases_executed"] == expected_cases
    and summary["cases_by_outcome"] == expected_outcomes
    and summary["requests_failed_http"] == 0
):
    raise SystemExit("Round lacks complete verified positive-operation and mandatory-case coverage")
PYTHON
