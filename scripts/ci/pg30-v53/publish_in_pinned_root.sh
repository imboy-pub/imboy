#!/usr/bin/env bash
# Invoked in the matching pinned Ubuntu publisher root, with read-only code mounts.
set -euo pipefail
umask 077
[[ $# == 5 ]] || exit 2
repo=$1
sha=$2
root=$3
pg=$4
phase=$5
[[ "$phase" == build || "$phase" == publish ]]
[[ "$pg" == /opt/imboy/runtime/postgresql && "$sha" =~ ^[a-f0-9]{40}$ ]]
[[ $(git -C "$repo" rev-parse HEAD) == "$sha" && -d $root &&
   -r /etc/apt/pg30-official.sources && -w $root ]]
if [[ "$phase" == build ]]; then
    [[ ! -e "$pg" && ! -L "$pg" && -w "${pg%/*}" ]]
else
    [[ -d "$pg" && -r "$pg/bin/pg_config" ]]
fi
mkdir -p "$root/publisher-proof"
snapshot=$(sed -n 's|^URIs: https://snapshot.ubuntu.com/ubuntu/\([0-9TZ]*\)/$|\1|p' /etc/apt/pg30-official.sources)
[[ "$snapshot" == "${PG30_APT_SNAPSHOT:?}" ]]
export PATH="$root/otp/bin:$PATH" LD_LIBRARY_PATH="$pg/lib"
backend="$root/backend-out/backend"
if [[ "$phase" == build ]]; then
    # No services, local DB, credential mounts or old payload.
    export PG30_DIAGNOSTICS_FILE="$root/evidence/fixture-stages.tsv"
    source "$(dirname "$0")/diagnostics.sh"
    pg30_capture native_deps "$root/native-deps.private.log" \
        bash "$repo/deploy/native-shell/tools/build-native-dependencies.sh" --repo "$repo" \
        --sha "$sha" --work "$root/native-deps" --otp-prefix "$root/otp" --pg-prefix "$pg" --jobs 1
    pg30_capture baseline_release "$root/baseline-release.private.log" \
        bash "$repo/deploy/native-shell/tools/build-backend.sh" --repo "$repo" \
        --sha "$sha" --out "$root/backend-out" --jobs 3
    (cd "$backend" && sha256sum --quiet -c BUILD_FILES.sha256)
    # Migration 413 checks for this C verifier at runtime. Build it from the
    # frozen candidate with the payload PGXS and ship it inside the payload so
    # the fixture image needs no compiler and FILES.sha256 covers the module.
    witness="$root/witness-build"
    mkdir -m 700 "$witness"
    cp -- "$repo/scripts/ops/migration/witness/Makefile" \
        "$repo/scripts/ops/migration/witness/imboy_verify_ed25519.c" "$witness/"
    pg30_capture witness_verifier "$root/witness-verifier.private.log" \
        make -C "$witness" PG_CONFIG="$pg/bin/pg_config"
    install -m 755 "$witness/imboy_verify_ed25519.so" "$pg/lib/imboy_verify_ed25519.so"
    test -f "$pg/lib/imboy_verify_ed25519.so"
    pg_version=$("$pg/bin/postgres" --version)
    [[ "$pg_version" == 'postgres (PostgreSQL) 18.7' ]]
    sharedir=$("$pg/bin/pg_config" --sharedir)
    for extension in pgcrypto pg_jieba timescaledb vector postgis pg_trgm btree_gin btree_gist citext unaccent intarray pg_stat_statements; do
        test -f "$sharedir/extension/$extension.control"
    done
    {
        printf 'postgres=%s\nextension_controls=12/12\napt_snapshot=%s\n' "$pg_version" "$snapshot"
        printf 'witness_verifier=imboy_verify_ed25519.so\n'
        printf 'backend_build_manifest_sha256='
        sha256sum "$backend/BUILD_FILES.sha256" | cut -d ' ' -f 1
        printf 'full_pg30=NOT_RUN\n'
    } > "$root/publisher-proof/build.txt"
    exit 0
fi
# Publisher tooling's installed-package receipts are now evaluated in exactly
# the same immutable base + APT snapshot as the fixture. Never use host dpkg.
bash "$repo/deploy/native-shell/tools/prepare-payload.sh" --repo "$repo" \
    --sha "$sha" --release-dir "$backend" --pg-prefix "$pg" --garage-bin "$root/native-deps/garage" \
    --release-id v53-940ee56d2-x64 --out "$root/publisher-payload"
lock="$root/publisher-payload/metadata/host-runtime-packages.tsv"
# Ubuntu Apt may also move the Essential glibc companion. Use only
# the actual installed record from this immutable publisher package root.
IFS=$'\t' read -r pkg version arch state origin < <(
    dpkg-query -W -f='${Package}\t${Version}\t${Architecture}\t${db:Status-Status}\t${source:Package}\n' -- libc-bin
)
[[ "$pkg:$arch:$state:$origin" == libc-bin:amd64:installed:glibc ]]
printf '%s\t%s\t%s\n' "$pkg" "$version" "$arch" > "$root/publisher-proof/libc-bin.tsv"
bash "$(dirname -- "${BASH_SOURCE[0]}")/apt_glibc_pair.sh" "$lock" \
    "$root/publisher-proof/libc-bin.tsv" "$root/publisher-proof/fixture-checked-runtime.tsv"
{
    printf 'apt_snapshot=%s\npublisher_os=ubuntu:24.04/amd64\n' "$snapshot"
    printf 'publisher_runtime_lock_sha256='
    sha256sum "$lock" | cut -d ' ' -f1
    printf 'publisher_runtime_lock_rows=%s\n' "$(awk 'NR>1 {n++} END {print n+0}' "$lock")"
    printf 'fixture_runtime_lock_sha256='
    sha256sum "$root/publisher-proof/fixture-checked-runtime.tsv" | cut -d ' ' -f 1
    printf 'libc_bin_pin_sha256='
    sha256sum "$root/publisher-proof/libc-bin.tsv" | cut -d ' ' -f 1
} > "$root/publisher-proof/publisher-lock.txt"
