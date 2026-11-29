#!/usr/bin/env bash
# Read-only AC-44 Compose evidence gate. See deploy/README.md.
set -euo pipefail
here="$(CDPATH= cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)"
die() { printf 'Deployment evidence rejected: %s\n' "$*" >&2; exit 1; }

file_sha256() {
  local digest
  digest="$(openssl dgst -sha256 -r)" || return 1
  printf '%s\n' "${digest%% *}"
}

case "${1:-}" in
  review)
    [ "$#" -eq 2 ] || die "expected evidence file"
    [ -n "$2" ] && [ -r "$2" ] && [ -f "$2" ] || die "missing readable evidence file"
    bundle="$(CDPATH= cd "$(dirname -- "$2")" && pwd -P)" || die "cannot resolve evidence directory"
    today="$(date -u +%Y-%m-%d)"
    # Use stdin for a literal filename and only retain validated fields. Suppress
    # jq diagnostics that might print input from a malformed operator file.
    evidence="$(jq -ces --arg mode reviews --arg today "$today" \
      -f "$here/deployment-evidence.jq" <"$2" 2>/dev/null)" \
      || die "invalid, incomplete, unverified or expired reviews"

    attachments="$(jq -r '.reviews | to_entries[] | select(.value.status == "READY") |
      [.key, .value.evidence_path, .value.evidence_sha256] | @tsv' <<<"$evidence")" \
      || die "cannot read verified material references"
    if [ -n "$attachments" ]; then
      while IFS=$'\t' read -r obligation relative expected; do
        local_directory="$(CDPATH= cd "$(dirname -- "$bundle/$relative")" && pwd -P)" \
          || die "evidence attachment missing ($obligation)"
        case "$local_directory/" in "$bundle/"*) ;; *) die "evidence attachment outside bundle ($obligation)" ;; esac
        material="$local_directory/${relative##*/}"
        [ -r "$material" ] && [ -f "$material" ] && [ ! -L "$material" ] \
          || die "evidence attachment missing or invalid ($obligation)"
        actual="$(file_sha256 <"$material")" || die "cannot read evidence attachment ($obligation)"
        [ "$expected" = "$actual" ] || die "evidence attachment changed ($obligation)"
      done <<<"$attachments"
    fi
    jq -er .deployment_sha256 <<<"$evidence"
    ;;
  fingerprint)
    [ "$#" -ge 6 ] || die "expected layout, profile, selected profiles, backend, and Compose files"
    layout="$2" profile="$3" profiles="$4" backend="$5"; shift 5
    sources=""
    for file in "$@"; do
      [ -f "$file" ] && [ -r "$file" ] || die "Compose source missing"
      digest="$(file_sha256 <"$file")" || die "cannot read Compose source"
      sources="${sources:+$sources,}$digest"
    done
    jq -cSe -s --arg mode projection --arg layout "$layout" --arg profile "$profile" \
      --arg profiles "$profiles" --arg backend "$backend" --arg sources "$sources" \
      -f "$here/deployment-evidence.jq" 2>/dev/null | file_sha256 \
      || die "invalid Compose identity, policy or image; review digest-pinned images"
    ;;
  *) die "expected review or fingerprint";;
esac
