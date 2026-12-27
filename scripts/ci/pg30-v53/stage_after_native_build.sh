#!/usr/bin/env bash
# Runs only inside the separately authorized Actions native job. Core-lab prep, no outage.
set -Eeuo pipefail
umask 077
[[ $# == 4 ]] || {
    echo "usage: $0 FROZEN_REPO VERIFIED_NATIVE_PAYLOAD_DIR REVIEWED_UBUNTU_REPODIGEST EXACT_NATIVE_PSQL" >&2
    exit 2
}
SELF=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd -P)
source "$SELF/diagnostics.sh"
stage=publisher_receipts
pg30_mark "$stage" START 0 not_finished
# Keep original gate rc; publish only the named stage, never source stderr.
trap 'rc=$?; if ((rc)) && [[ -n "$stage" ]]; then pg30_mark "$stage" FAIL "$rc" invariant_refused; fi' EXIT
REPO=$(realpath -e -- "$1")
PAYLOAD=$(realpath -e -- "$2")
BASE=$3
PSQL=$(realpath -e -- "$4")
[[ "${GITHUB_ACTIONS:-}" == true && "${RUNNER_OS:-}" == Linux && "${RUNNER_ARCH:-}" == X64 ]]
[[ -d "${RUNNER_TEMP:?}" && -O $RUNNER_TEMP ]]
[[ $(git -C "$REPO" rev-parse HEAD) == 1334e93955c86e865aaf2f69363545864bda7555 &&
   $(git -C "$REPO" rev-parse 'HEAD^{tree}') == e3252d499285fa972a1a3558e7ec9810fff7631e &&
   -z $(git -C "$REPO" status --porcelain --untracked-files=normal) ]]
source "$REPO/deploy/native-shell/tools/lib-payload.sh"
payload_os
[[ $PAYLOAD_OS_ID:$PAYLOAD_OS_VERSION_ID == ubuntu:24.04 ]]
payload_verify_hashes "$PAYLOAD" CHECKSUMS.sha256
OUT=$(mktemp -d "$RUNNER_TEMP/pg30-v53-continuation.XXXXXXXX")
BACKEND=$PAYLOAD/payload/backend
payload_verify_hashes "$BACKEND" BUILD_FILES.sha256
pg30_mark "$stage" PASS 0 ok
stage=candidate_archive
pg30_mark "$stage" START 0 not_finished
# Use candidate-produced backend bytes, not the old Darwin/Rosetta packaged artifacts,
# and not the stale metadata template from the checkout.
tar --sort=name --mtime=@0 --owner=0 --group=0 --numeric-owner -C "$BACKEND" \
    -cf - bin erts-17.1.4 lib releases | gzip -n > "$OUT/frozen-1334e9395-relx.tar.gz"
archive_sha=$(sha256sum "$OUT/frozen-1334e9395-relx.tar.gz" | cut -d ' ' -f1)
pg30_mark "$stage" PASS 0 ok
stage=''
args=(--repo "$REPO" --release "$OUT/frozen-1334e9395-relx.tar.gz" --release-sha256 "$archive_sha"
      --build-receipt "$BACKEND/delivery-build/build.env" --scope core-lab)
pg30_capture candidate_archive_admission "$OUT/candidate-binding.private.log" \
    python3 -B "$SELF/prepare_v53.py" archive-check "${args[@]}"
bash "$SELF/build_pg_fixture.sh" "$REPO" "$PAYLOAD" "$BASE" > "$OUT/pg-image-build.receipt"
pg30_mark fixture_image_receipt START 0 not_finished
image=$(sed -n 's/^pg_fixture_image_id=//p' "$OUT/pg-image-build.receipt")
if [[ ! $image =~ ^sha256:[0-9a-f]{64}$ ]]; then
    pg30_mark fixture_image_receipt FAIL 1 invalid_fixture_image_id
    exit 1
fi
pg30_mark fixture_image_receipt PASS 0 ok
rc=0
pg30_capture fixture_launch_admission "$OUT/pg-prep-receipt.private.log" \
    python3 -B "$SELF/prepare_v53.py" fixture "${args[@]}" \
    --pg-image "$image" --psql "$PSQL" --launch-synthetic-fixture || rc=$?
if ((rc)); then
    owned=$(sed -n 's/^owned_prep_directory=//p' "$OUT/pg-prep-receipt.private.log")
    diag="$owned/pg-readiness-diagnostic.json"
    if [[ "$owned" == "$RUNNER_TEMP"/pg30-v53-prep-* && "$owned" != *$'\n'* &&
          -d "$owned" && ! -L "$owned" && -O "$owned" && -f "$diag" && ! -L "$diag" ]]; then
        cp -- "$diag" "${PG30_DIAGNOSTICS_FILE%/*}/pg-readiness-diagnostic.json"
    fi
    exit "$rc"
fi
cat -- "$OUT/pg-prep-receipt.private.log"
printf 'continuation_root=%s\n' "$OUT"
printf 'status=PREP_ONLY_NOT_PG30_ACCEPTANCE\n'
