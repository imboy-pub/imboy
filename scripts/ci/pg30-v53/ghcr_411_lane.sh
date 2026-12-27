#!/usr/bin/env bash
# Only the reviewed no-outage workflow supplies credentials. No default registry profile.
set -euo pipefail
umask 077
[[ ${GITHUB_REPOSITORY:-} == imboy-pub/pg30-ci && ${GITHUB_REPOSITORY_ID:-} == 1513367854 && ${GITHUB_REF:-} == refs/heads/ci/pg30-411-v63-dualslot &&
   ${PG30_FORMAL_PAIR:-} == 411-v63 && ${GITHUB_RUN_ATTEMPT:-} == 1 && ${GITHUB_EVENT_NAME:-} == push ]]
user=${GITHUB_ACTOR:?}
[[ ${PG30_APPROVED_SHA:?} == "${GITHUB_SHA:?}" && $GITHUB_SHA =~ ^[a-f0-9]{40}$ ]]
lane=$(cd "$(dirname "$0")" && pwd)
oras="${RUNNER_TEMP:?}/pg30-oras"
case "${1:-}" in
  inputs) [[ ${GITHUB_JOB:-} == dualslot-rehearsal ]]; package=pg30-inputs ;;
  t6) [[ ${GITHUB_JOB:-} == publish-t6 ]]; package=pg30-t6 ;;
  *) exit 2 ;;
esac
registry="ghcr.io/imboy-pub/$package"
[[ ${PG30_ORAS_SHA256:?} =~ ^[a-f0-9]{64}$ ]]
printf '%s  %s\n' "$PG30_ORAS_SHA256" "$oras" | sha256sum -c - >/dev/null
private_package() {
  gh api --hostname github.com --method GET "orgs/imboy-pub/packages/container/$package" |
    jq -e --arg name "$package" '.name==$name and .visibility=="private" and
      .package_type=="container" and .owner.login=="imboy-pub" and .repository==null' >/dev/null
}
# Installation tokens are job-scoped. Confirm that the repository is still private.
gh api --hostname github.com --method GET repos/imboy-pub/pg30-ci |
  jq -e '.id==1513367854 and .private==true and .full_name=="imboy-pub/pg30-ci" and .fork==false' >/dev/null
private_package
tmp=$(mktemp -d "$RUNNER_TEMP/pg30-auth-XXXXXXXX")
auth="$tmp/config.json"
trap 'rm -f -- "$auth"' EXIT
printf '%s' "${GH_TOKEN:?}" | "$oras" login --registry-config "$auth" --username "$user" --password-stdin ghcr.io >/dev/null
unset GH_TOKEN

pull() {
  local role=$1 pin=$2 target=$3
  [[ $pin =~ ^sha256:[a-f0-9]{64}$ ]]
  "$oras" cp --from-registry-config "$auth" --to-oci-layout "$registry@$pin" "$target:$role" >/dev/null
}

if [[ $1 == inputs ]]; then
  dest="$RUNNER_TEMP/pg30-verified"
  mkdir -m 700 "$dest"
  for role in bases blue green; do
    case $role in
      bases) pin=${BASES_OCI:?}; sha=${PG30_411_PACK:?} ;;
      blue) pin=${BLUE_OCI:?}; sha=${PG30_411_BLUE:?} ;;
      green) pin=${GREEN_OCI:?}; sha=${PG30_411_GREEN:?} ;;
    esac
    pull "$role" "$pin" "$tmp/$role"
    python3 -B "$lane/ghcr_411.py" unpack "$role" "$tmp/$role" "$dest" --manifest "$pin" --sha256 "$sha"
  done
else
  root=${PG30_ROOT:?}
  pin=${T6_OCI:?}
  [[ $pin =~ ^sha256:[a-f0-9]{64}$ && ${SEALED_SHA:?} =~ ^[a-f0-9]{64}$ ]]
  binding=(--manifest "$pin" --sha256 "$SEALED_SHA" --pair "${PG30_PAIR_SHA256:?}" --controller "${GITHUB_SHA:?}")
  python3 -B "$lane/ghcr_411.py" plan t6 "$root/t6.oci" "$tmp/readback" --package "$registry" "${binding[@]}" >/dev/null
  "$oras" cp --to-registry-config "$auth" --from-oci-layout "$root/t6.oci:t6" "$registry:t6-${pin#sha256:}" >/dev/null
  pull t6 "$pin" "$tmp/readback"
  python3 -B "$lane/ghcr_411.py" unpack t6 "$tmp/readback" "$tmp" "${binding[@]}"
  cmp -s "$root/t6.age" "$tmp/t6.age"
  printf 'T6 ciphertext verified %s %s\n' "$pin" "$SEALED_SHA"
fi
