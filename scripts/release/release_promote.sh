#!/usr/bin/env bash

_find_repo_root() {
  local dir
  dir="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)" || return 1
  while [[ "$dir" != "/" ]]; do
    if [[ -f "$dir/Makefile" && -d "$dir/src" && -d "$dir/scripts" ]]; then
      printf '%s\n' "$dir"
      return 0
    fi
    dir="$(dirname "$dir")"
  done
  return 1
}
# Promote four already-verified digests without rebuilding or overwriting tags.
# 默认只检查；--apply 写 Registry 前读取 IMBOY_RELEASE_EVIDENCE_FILE。
set -euo pipefail
apply=false
if [[ "${1:-}" = --apply ]]; then apply=true; shift; fi
[[ $# = 5 ]] || { echo 'Usage: release_promote.sh [--apply] VERSION BACKEND@sha256:... ADMIN@sha256:... WIDGET@sha256:... PG18@sha256:...' >&2; exit 2; }
version="$1"; shift
script_dir="$(dirname "${BASH_SOURCE[0]}")"
bash "$script_dir/release_version.sh" "v$version" >/dev/null
if [[ "$apply" = true ]]; then
  python3 "$script_dir/validation/validate_release_evidence.py" -- "${IMBOY_RELEASE_EVIDENCE_FILE:-}" "$version" "$@"
fi
tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT
refs=("$@")
components=(backend admin widget pg18)
targets=()
missing=()
approved_owner="${IMBOY_RELEASE_OWNER:-imboy-pub}"
# macOS 自带 /bin/bash 3.2 不支持 bash 4 的双下括号小写展开（bad substitution
# 直接退出），本脚本要求在带 Docker 的操作机上可跑（含 macOS Docker Desktop），
# 用 POSIX tr 做小写归一，bash 3.2 与 bash 5 行为一致（GHCR 路径必须全小写）。
approved_owner="$(printf '%s' "$approved_owner" | tr '[:upper:]' '[:lower:]')"

target_state() {
  local target="$1" expected="$2" actual
  if actual="$(docker buildx imagetools inspect "$target" --format '{{.Manifest.Digest}}' 2>"$tmp/error")"; then
    [[ "$actual" = "$expected" ]] || { echo "Refusing to replace existing release tag: $target ($actual != $expected)" >&2; return 1; }
    printf 'same\n'
  elif grep -Eqi 'unauthorized|denied|forbidden|timeout|timed out|TLS|connection' "$tmp/error"; then
    cat "$tmp/error" >&2
    return 1
  elif grep -Eqi 'manifest unknown|MANIFEST_UNKNOWN|: not found' "$tmp/error"; then
    printf 'missing\n'
  else
    cat "$tmp/error" >&2
    echo "Cannot establish target absence: $target" >&2
    return 1
  fi
}

# Check ALL targets before the first write. Authentication/network failures
# are not evidence that a tag is absent. Source lookup establishes repository
# read access before accepting a MANIFEST_UNKNOWN response for a target tag.
for i in "${!refs[@]}"; do
  ref="${refs[$i]}"
  [[ "$ref" =~ ^ghcr\.io/([a-z0-9][a-z0-9-]*)/imboy-${components[$i]}@sha256:[0-9a-f]{64}$ ]] \
    || { echo "Unexpected image source: $ref" >&2; exit 1; }
  current_owner="${BASH_REMATCH[1]}"
  [[ "$current_owner" = "$approved_owner" ]] || { echo 'Image owner does not match IMBOY_RELEASE_OWNER' >&2; exit 1; }
  expected="${ref##*@}"
  source_digest="$(docker buildx imagetools inspect "$ref" --format '{{.Manifest.Digest}}')"
  [[ "$source_digest" = "$expected" ]] || { echo "Source digest mismatch: $ref" >&2; exit 1; }
  target="${ref%@*}:$version"
  targets+=("$target")
  missing+=("$(target_state "$target" "$expected")")
  printf '%s <- %s (%s)\n' "$target" "$ref" "${missing[$i]}"
done

[[ "$apply" = true ]] || exit 0
for i in "${!refs[@]}"; do
  # Registry tagging has no compare-and-swap. External writers must obey the
  # same release-version serialization policy; recheck each target before write.
  state="$(target_state "${targets[$i]}" "${refs[$i]##*@}")"
  if [[ "$state" = missing ]]; then
    docker buildx imagetools create --prefer-index=false \
      --tag "${targets[$i]}" "${refs[$i]}"
  fi
  actual="$(docker buildx imagetools inspect "${targets[$i]}" --format '{{.Manifest.Digest}}')"
  [[ "$actual" = "${refs[$i]##*@}" ]] || { echo "Promotion digest mismatch: ${targets[$i]}" >&2; exit 1; }
done
