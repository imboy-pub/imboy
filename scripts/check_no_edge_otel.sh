#!/usr/bin/env bash
# check_no_edge_otel.sh — B16 static gate (S3S-20261130-V3, owner B4)
#
# Zero-residue assertions for the download-Edge / OTEL-Collector retirement.
# Assertion list = AUDIT.md §8 items 1-9. Fail-closed: every violation is
# printed as "file:line:text" and the script exits non-zero.
#
# Usage:
#   scripts/check_no_edge_otel.sh [--phase pre|post] [--allowlist FILE]
#                                 [--allow-missing-retired]
#
# Phases:
#   pre  (default)  OTEL rules (item 7) and the multipart_upload_retired
#                   reverse assertion (item 9) are enforced as zero/present;
#                   all Edge rules (items 1-6, 8) are compared against the
#                   same greps at HEAD: per-rule hit counts must NOT grow
#                   (B13 will zero them). Item 9 may be relaxed during the
#                   transition window only via --allow-missing-retired.
#   post            Edge rules must be zero-hit, the two retirement files
#                   must not exist, and multipart_upload_retired must exist.
#                   This is the B11/B13 done-signal gate.
#
# --allowlist FILE: one grep -E regex per line; a violation is exempt when a
#     regex matches its "file:line:text" rendering. Lines starting with '#'
#     are comments. Use for documented, temporary exceptions only.
#
# Always excluded from scans (history/evidence, AUDIT §9): .git, _build,
#     CHANGELOG*, docs/qa, docs/architecture, scripts/archive.
#     deploy/nginx/prod-vhosts/s3.imboy.pub.conf is excluded from the nginx
#     route rule only (it is the Garage vhost this gate must not touch).

set -u
set -o pipefail
export LC_ALL=C

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$REPO_ROOT" || exit 2

PHASE="pre"
ALLOWLIST=""
ALLOW_MISSING_RETIRED=0

usage() { sed -n '2,30p' "${BASH_SOURCE[0]}" | sed 's/^# \{0,1\}//'; exit 2; }
while [ $# -gt 0 ]; do
  case "$1" in
    --phase) PHASE="${2:?--phase needs a value}"; shift 2 ;;
    --phase=*) PHASE="${1#*=}"; shift ;;
    --allowlist) ALLOWLIST="${2:?--allowlist needs a value}"; shift 2 ;;
    --allowlist=*) ALLOWLIST="${1#*=}"; shift ;;
    --allow-missing-retired) ALLOW_MISSING_RETIRED=1; shift ;;
    -h|--help) usage ;;
    *) echo "check_no_edge_otel.sh: unknown argument: $1" >&2; exit 2 ;;
  esac
done

case "$PHASE" in
  pre|post) ;;
  *) echo "check_no_edge_otel.sh: --phase must be pre or post (got: $PHASE)" >&2; exit 2 ;;
esac

if [ -n "$ALLOWLIST" ] && [ ! -r "$ALLOWLIST" ]; then
  printf 'GATE-ERROR: unreadable allowlist: %s\n' "$ALLOWLIST" >&2
  exit 2
fi
if [ "$PHASE" = post ] && [ "$ALLOW_MISSING_RETIRED" = 1 ]; then
  printf 'GATE-ERROR: --allow-missing-retired is only for pre phase\n' >&2
  exit 2
fi

# git pathspec exclusions applied to every scan (history/evidence only).
# Long-form exclude magic: this repo is built/tested with Apple Git, whose
# short ':!'/':^' forms error out ("Unimplemented pathspec magic").
EXCL=(':(exclude).git' ':(exclude)_build' ':(exclude)CHANGELOG*' ':(exclude)docs/qa'
    ':(exclude)docs/architecture' ':(exclude)scripts/archive'
    ':(exclude)scripts/check_no_edge_otel.sh' ':(exclude)scripts/b16_post_allowlist.txt')

# name|grep -E pattern|comma-separated extra pathspecs (empty = whole tree minus EXCL)
# Edge bucket (zero in post; not-growing vs HEAD in pre):
EDGE_RULES=(
  "modules|attachment_edge_proxy_handler|attachment_edge_redirect|attachment_edge_authorize_handler|"
  "env|EDGE_UPSTREAM|EDGE_AUTHORIZE_URL|EDGE_INTERNAL_TOKEN|EDGE_PORT|EDGE_EBIN|EDGE_CODE_PATHS|EDGE_READY|IMBOY_TEST_EDGE_PORT|"
  "compose|imboy_edge|prod_imboy_edge|(^|[^A-Za-z0-9_])test_edge([^A-Za-z0-9_]|$)|edge_health_vm_args|edge_healthcheck|(^|[^0-9a-fA-F])13990([^0-9a-fA-F]|$)|"
  "helm|download-edge|edgeInternalToken|deploy/helm"
  "nginx|location[^\n]*/edge|/_avatar|edge_upstream|imboy_edge|deploy/nginx,:(exclude)deploy/nginx/prod-vhosts/s3.imboy.pub.conf"
  "config-keys|edge_base_url|edge_internal_token|avatar_edge_base_url|edge_ready|edge_not_configured|"
)
# Zero in BOTH phases:
OTEL_RULES=(
  "otel|uptrace_otelcol|test_uptrace_otelcol|UPTRACE_OTELCOL_IMAGE|otel-collector\.yml|"
)
# Reverse assertion (item 9): the marker MUST exist.
RETIRED_MARKER="multipart_upload_retired"

VIOLATIONS=0

emit() { printf '%s\n' "$*"; }
fail() { emit "GATE-FAIL: $*"; VIOLATIONS=$((VIOLATIONS + 1)); }

# parse_rule SPEC -> RULE_NAME, RULE_PAT, RULE_PATHS (array)
parse_rule() {
  local spec="$1"
  RULE_NAME="${spec%%|*}"
  local rest="${spec#*|}"
  RULE_PAT="${rest%|*}"
  local pats="${rest##*|}"
  RULE_PATHS=()
  if [ -n "$pats" ]; then
    local IFS=','
    read -ra RULE_PATHS <<< "$pats"
  fi
}

# grep_hits REV PATTERN PATHS... -> hits (or empty)
# Output is normalized: "git grep <rev>" prefixes lines with "<rev>:", strip
# it so worktree and HEAD hit lists compare line-for-line.
grep_hits() {
  local rev="$1"; local pat="$2"; shift 2
  local out rc
  local revision=()
  [ -z "$rev" ] || revision=("$rev")
  if out="$(git grep -nIE --no-color -e "$pat" "${revision[@]}" -- "${EXCL[@]}" "$@")"; then
    printf '%s\n' "$out" | sed "s#^${rev:+$rev:}##"
  else
    rc=$?
    # git grep: 1 means no match; any other nonzero is a scan failure.
    [ "$rc" -eq 1 ] && return 0
    printf 'GATE-ERROR: git grep failed (status %s)\n' "$rc" >&2
    return 2
  fi
}

# allowlisted "file:line:text" -> return 0 if exempt
is_exempt() {
  [ -n "$ALLOWLIST" ] || return 1
  local rx
  while IFS= read -r rx || [ -n "$rx" ]; do
    case "$rx" in ''|'#'*) continue ;; esac
    printf '%s' "$1" | grep -qE "$rx" && return 0
  done < "$ALLOWLIST"
  return 1
}

report_hits() { # RULE_NAME RULE_LABEL HITS
  local label="$1" hits="$2"
  if [ -z "$hits" ]; then return 0; fi
  local total=0
  while IFS= read -r line; do
    [ -n "$line" ] || continue
    if is_exempt "$line"; then
      emit "GATE-ALLOW(ed) [$label] $line"
    else
      fail "[$label] $line"
    fi
    total=$((total + 1))
  done <<< "$hits"
}

head_sha="$(git rev-parse --short HEAD)" || exit 2
emit "== check_no_edge_otel.sh phase=$PHASE (repo: $head_sha) =="

# ---- OTEL rules: zero in both phases (only explicit allowlist exemptions) ----
for spec in "${OTEL_RULES[@]}"; do
  parse_rule "$spec"
  hits="$(grep_hits '' "$RULE_PAT" "${RULE_PATHS[@]}")" || exit 2
  report_hits "$RULE_NAME" "$hits"
done

# ---- Reverse assertion: multipart_upload_retired must exist (item 9) ----
retired="$(grep_hits '' '^[[:space:]]*<<"multipart_upload_retired">>,?
if [ -z "$retired" ]; then
  if [ "$ALLOW_MISSING_RETIRED" = 1 ]; then
    emit "GATE-WARN: '$RETIRED_MARKER' not found in src/api/attach_handler.erl (allowed by --allow-missing-retired; B1 lane pending)"
  else
    fail "item9 reverse assertion: '$RETIRED_MARKER' not found in src/api/attach_handler.erl (multipart 410 retirement marker missing; lands with the B1 lane)"
  fi
fi

# ---- Edge rules ----
if [ "$PHASE" = post ]; then
  # items 1-6, 8: zero-hit required
  for spec in "${EDGE_RULES[@]}"; do
    parse_rule "$spec"
    hits="$(grep_hits '' "$RULE_PAT" "${RULE_PATHS[@]}")" || exit 2
    report_hits "$RULE_NAME" "$hits"
  done
  # item 1 file existence: must be gone
  for f in priv/workers/download_edge.escript scripts/start_download_edge.sh; do
    if [ -e "$f" ]; then fail "item1 file still present: $f"; fi
  done
else
  # pre: per-rule count must not grow relative to HEAD (fail-closed on growth)
  for spec in "${EDGE_RULES[@]}"; do
    parse_rule "$spec"
    wt="$(grep_hits '' "$RULE_PAT" "${RULE_PATHS[@]}")" || exit 2
    wt="$(printf '%s\n' "$wt" | sort)" || exit 2
    hd="$(grep_hits HEAD "$RULE_PAT" "${RULE_PATHS[@]}")" || exit 2
    hd="$(printf '%s\n' "$hd" | sort)" || exit 2
    grew="$(comm -13 <(printf '%s\n' "$hd") <(printf '%s\n' "$wt") | sed '/^$/d' || true)"
    newv=0
    while IFS= read -r line; do
      [ -n "$line" ] || continue
      if is_exempt "$line"; then emit "GATE-ALLOW(ed) [$RULE_NAME] $line"; continue; fi
      if [ "$newv" -eq 0 ]; then fail "edge rule '$RULE_NAME' grew vs HEAD; new refs:"; fi
      newv=$((newv + 1))
      emit "  + $line"
    done <<< "$grew"
    if [ "$newv" -eq 0 ]; then
      emit "GATE-OK [$RULE_NAME] not-growing vs HEAD ($(printf '%s\n' "$wt" | grep -c .) refs)"
    fi
  done
fi

# ---- verdict ----
if [ "$VIOLATIONS" -gt 0 ]; then
  emit "== FAIL: $VIOLATIONS violation(s) =="
  exit 1
fi
emit "== PASS: no violations (phase=$PHASE) =="
 src/api/attach_handler.erl)" || exit 2
if [ -z "$retired" ]; then
  if [ "$ALLOW_MISSING_RETIRED" = 1 ]; then
    emit "GATE-WARN: '$RETIRED_MARKER' not found in src/api/attach_handler.erl (allowed by --allow-missing-retired; B1 lane pending)"
  else
    fail "item9 reverse assertion: '$RETIRED_MARKER' not found in src/api/attach_handler.erl (multipart 410 retirement marker missing; lands with the B1 lane)"
  fi
fi

# ---- Edge rules ----
if [ "$PHASE" = post ]; then
  # items 1-6, 8: zero-hit required
  for spec in "${EDGE_RULES[@]}"; do
    parse_rule "$spec"
    hits="$(grep_hits '' "$RULE_PAT" "${RULE_PATHS[@]}")" || exit 2
    report_hits "$RULE_NAME" "$hits"
  done
  # item 1 file existence: must be gone
  for f in priv/workers/download_edge.escript scripts/start_download_edge.sh; do
    if [ -e "$f" ]; then fail "item1 file still present: $f"; fi
  done
else
  # pre: per-rule count must not grow relative to HEAD (fail-closed on growth)
  for spec in "${EDGE_RULES[@]}"; do
    parse_rule "$spec"
    wt="$(grep_hits '' "$RULE_PAT" "${RULE_PATHS[@]}")" || exit 2
    wt="$(printf '%s\n' "$wt" | sort)" || exit 2
    hd="$(grep_hits HEAD "$RULE_PAT" "${RULE_PATHS[@]}")" || exit 2
    hd="$(printf '%s\n' "$hd" | sort)" || exit 2
    grew="$(comm -13 <(printf '%s\n' "$hd") <(printf '%s\n' "$wt") | sed '/^$/d' || true)"
    newv=0
    while IFS= read -r line; do
      [ -n "$line" ] || continue
      if is_exempt "$line"; then emit "GATE-ALLOW(ed) [$RULE_NAME] $line"; continue; fi
      if [ "$newv" -eq 0 ]; then fail "edge rule '$RULE_NAME' grew vs HEAD; new refs:"; fi
      newv=$((newv + 1))
      emit "  + $line"
    done <<< "$grew"
    if [ "$newv" -eq 0 ]; then
      emit "GATE-OK [$RULE_NAME] not-growing vs HEAD ($(printf '%s\n' "$wt" | grep -c .) refs)"
    fi
  done
fi

# ---- verdict ----
if [ "$VIOLATIONS" -gt 0 ]; then
  emit "== FAIL: $VIOLATIONS violation(s) =="
  exit 1
fi
emit "== PASS: no violations (phase=$PHASE) =="
