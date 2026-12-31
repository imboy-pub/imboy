#!/usr/bin/env bash
# Build only a candidate-bound ephemeral CI PG image. No checkout mutation, push, or runtime start.
set -Eeuo pipefail
umask 077
[[ "$#" == 3 ]] || { echo "usage: $0 FROZEN_REPO VERIFIED_NATIVE_PAYLOAD_DIR REVIEWED_UBUNTU_REPODIGEST" >&2; exit 2; }
SELF=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd -P)
source "$SELF/diagnostics.sh"
stage=fixture_inputs
pg30_mark "$stage" START 0 not_finished
trap 'rc=$?; if ((rc)) && [[ -n "$stage" ]]; then pg30_mark "$stage" FAIL "$rc" invariant_refused; fi' EXIT
REPO=$(realpath -e -- "$1")
PAYLOAD=$(realpath -e -- "$2")
BASE=$3
snap=${PG30_APT_SNAPSHOT:?}
[[ $snap =~ ^20[0-9]{6}T[0-9]{6}Z$ ]]
SHA=940ee56d20882ab1be960268a6bf72e44635eb73
TREE=1c66c6b6812c46375798e9deef175422544f75fd
[[ "${GITHUB_ACTIONS:-}" == true && "${RUNNER_OS:-}" == Linux && "${RUNNER_ARCH:-}" == X64 ]]
[[ $(git -C "$REPO" rev-parse HEAD) == "$SHA" && $(git -C "$REPO" rev-parse 'HEAD^{tree}') == "$TREE" ]]
[[ -z $(git -C "$REPO" status --porcelain --untracked-files=normal) ]]
[[ $BASE =~ ^(docker[.]io/library/)?ubuntu@sha256:[0-9a-f]{64}$ ]]
[[ ! ( -n "${DOCKER_HOST:-}" && -n "${DOCKER_CONTEXT:-}" ) ]]
endpoint=${DOCKER_HOST:-$(docker context inspect --format '{{.Endpoints.docker.Host}}')}
[[ $endpoint == unix:///* ]]
[[ $(docker image inspect --format '{{.Os}}/{{.Architecture}}' "$BASE") == linux/amd64 ]]
. "$REPO/deploy/native-shell/tools/lib-payload.sh"
payload_os
[[ $PAYLOAD_OS_ID:$PAYLOAD_OS_VERSION_ID == ubuntu:24.04 ]]
payload_verify_hashes "$PAYLOAD" CHECKSUMS.sha256
for pair in "SOURCE_SHA=$SHA" "ARCH=x86_64" "OS_ID=ubuntu" "OS_VERSION_ID=24.04" "PG_VERSION=18.7" "MIGRATION_HEAD=413"; do
    field=${pair%%=*}
    [[ $(payload_value "$PAYLOAD/metadata/release.env" "$field") == "${pair#*=}" ]]
done
PG="$PAYLOAD/payload/postgresql"
payload_verify_hashes "$PG" FILES.sha256
pg_hash=$(sha256sum "$PG/FILES.sha256" | cut -d ' ' -f 1)
[[ $(payload_value "$PAYLOAD/metadata/release.env" PG_PAYLOAD_SHA256) == "$pg_hash" ]]
cmp "$PAYLOAD/metadata/upstream-native-pins.json" "$REPO/scripts/ci/native-eunit-pins.json"
publisher_lock="$PAYLOAD/metadata/host-runtime-packages.tsv"
binding="${PG30_ROOT:?}/publisher-proof/publisher-lock.txt"
libc_companion="$PG30_ROOT/publisher-proof/libc-bin.tsv"
[[ ! -L $binding && -f $libc_companion && ! -L $libc_companion &&
   $(payload_value "$binding" apt_snapshot) == "$snap" &&
   $(payload_value "$binding" publisher_runtime_lock_sha256) == "$(sha256sum "$publisher_lock" | cut -d ' ' -f 1)" &&
   $(payload_value "$binding" libc_bin_pin_sha256) == "$(sha256sum "$libc_companion" | cut -d ' ' -f 1)" ]]
[[ -d "${RUNNER_TEMP:?}" && -O $RUNNER_TEMP ]]
context=$(mktemp -d "$RUNNER_TEMP/pg30-v53-image.XXXXXXXX")
lock="$context/packages.tsv"
bash "$SELF/apt_glibc_pair.sh" "$publisher_lock" "$libc_companion" "$lock"
[[ $(payload_value "$binding" fixture_runtime_lock_sha256) == "$(sha256sum "$lock" | cut -d ' ' -f 1)" ]]
# These shareable files contain only public Ubuntu package name/version/architecture.
# Preserve the original immutable publisher lock and the one-name fixture extension.
(
    . "$REPO/deploy/native-shell/tools/lib-host-packages.sh"
    HOST_NATIVE_ARCH=amd64
    host_load_lock "$publisher_lock"
    host_load_lock "$lock"
    cp -- "$publisher_lock" "${PG30_DIAGNOSTICS_FILE%/*}/exact-ubuntu-runtime-lock.tsv"
    cp -- "$lock" "${PG30_DIAGNOSTICS_FILE%/*}/fixture-effective-runtime-lock.tsv"
)
mkdir -m 700 "$context/pg"
# Explicit runnable subset, never whole host prefix or any data/secrets/logs.
for sub in bin lib share; do cp -a -- "$PG/$sub" "$context/pg/"; done
payload_check_tree "$context/pg"
cp -- "$REPO/deploy/native-shell/tools/lib-host-packages.sh" "$context/"
cp -- "$SELF/configure_ubuntu_snapshot.sh" "$SELF/apt_plan_audit.sh" "$context/"
cp -L -- /etc/ssl/certs/ca-certificates.crt "$context/bootstrap-ca.crt"
install -m 755 "$SELF/pg30-fixture-entrypoint.sh" "$context/entrypoint"
(
    cd "$context/pg"
    find . -type f -print0 | LC_ALL=C sort -z | xargs -0 sha256sum
) > "$context/PG-COPY.sha256"
cat > "$context/Dockerfile" <<'EOF'
ARG BASE
FROM ${BASE}
ARG FROZEN_SOURCE
ARG PG_PAYLOAD_SHA256
ARG APT_SNAPSHOT
LABEL org.imboy.pg30.source="${FROZEN_SOURCE}" org.imboy.pg30.pg-payload-sha256="${PG_PAYLOAD_SHA256}" org.imboy.pg30.apt-snapshot="${APT_SNAPSHOT}"
SHELL ["/bin/bash", "-euo", "pipefail", "-c"]
COPY packages.tsv lib-host-packages.sh configure_ubuntu_snapshot.sh apt_plan_audit.sh /tmp/pg30-build/
COPY --chown=0:0 --chmod=0644 bootstrap-ca.crt /etc/apt/pg30-bootstrap-ca.crt
RUN bash /tmp/pg30-build/configure_ubuntu_snapshot.sh "$APT_SNAPSHOT" /etc/apt/pg30-bootstrap-ca.crt; \
    payload_die() { echo "$*" >&2; exit 2; }; \
    payload_need() { command -v "$1" >/dev/null || payload_die "missing tool $1"; }; \
    source /tmp/pg30-build/lib-host-packages.sh; \
    HOST_NATIVE_ARCH=$(dpkg --print-architecture); [[ $HOST_NATIVE_ARCH == amd64 ]]; \
    host_load_lock /tmp/pg30-build/packages.tsv; \
    export DEBIAN_FRONTEND=noninteractive LC_ALL=C; \
    if ! apt-get -s install --no-install-recommends "${HOST_LOCK_SPECS[@]}" > /tmp/pg30-build/apt-plan; then \
        for key in "${HOST_LOCK_KEYS[@]}"; do \
            pkg=${key%:*}; arch=${key##*:}; version=${HOST_LOCK_VERSION[$key]}; \
            row=$(host_dpkg_record "$pkg" || :); \
            spec="$key=$version"; [[ $arch != all ]] || spec="$pkg=$version"; \
            if [[ $row != "$pkg"$'\t'"$version"$'\t'"$arch" ]] && \
               ! apt-cache show "$spec" 2>/dev/null | grep -Fx "Version: $version" >/dev/null; then \
                printf 'PG30_APT_MISSING\t%s\t%s\t%s\n' "$pkg" "$version" "$arch" >&2; \
            fi; \
        done; \
        printf 'PG30_APT_REFUSED:resolver\n' >&2; \
        exit 2; \
    fi; \
    if ! (host_validate_apt_plan /tmp/pg30-build/apt-plan); then \
        bash /tmp/pg30-build/apt_plan_audit.sh /tmp/pg30-build/packages.tsv /tmp/pg30-build/apt-plan >&2; \
        printf 'PG30_APT_REFUSED:lock_policy\n' >&2; \
        exit 2; \
    fi; \
    apt-get -y install --no-install-recommends "${HOST_LOCK_SPECS[@]}"; \
    for key in "${HOST_LOCK_KEYS[@]}"; do \
        row=$(host_dpkg_record "${key%:*}"); \
        [[ $row == "${key%:*}"$'\t'"${HOST_LOCK_VERSION[$key]}"$'\t'"${key##*:}" ]]; \
    done; \
    rm -rf -- /tmp/pg30-build /var/lib/apt/lists/*
COPY pg/ /opt/imboy/runtime/postgresql/
COPY PG-COPY.sha256 /tmp/pg30-native-pg.sha256
COPY entrypoint /usr/local/bin/pg30-fixture-entrypoint
ENV PGDATA=/var/lib/postgresql/data
ENV PATH="/opt/imboy/runtime/postgresql/bin:${PATH}" LD_LIBRARY_PATH="/opt/imboy/runtime/postgresql/lib"
RUN cd /opt/imboy/runtime/postgresql && sha256sum --quiet -c /tmp/pg30-native-pg.sha256 && \
    test "$(postgres --version)" = "postgres (PostgreSQL) 18.7" && \
    test "$(pg_config --sharedir)" = "/opt/imboy/runtime/postgresql/share" && \
    groupadd --system pg30_fixture && useradd --system --gid pg30_fixture pg30_fixture && \
    install -d -m 0700 -o pg30_fixture -g pg30_fixture "$PGDATA"
VOLUME ["/var/lib/postgresql"]
EXPOSE 5432
ENTRYPOINT ["/usr/local/bin/pg30-fixture-entrypoint"]
CMD ["postgres"]
EOF
# The separately authorized job uses only the signed, shared exact Ubuntu snapshot;
# no package pins fall back to 'latest'. An unavailable exact package fails closed.
printf 'local_fixture_image_context=%s\n' "$context"
pg30_mark "$stage" PASS 0 ok
stage=''
if pg30_capture fixture_image "$context/build.log" \
    docker build --platform linux/amd64 --pull=false --progress=plain --iidfile "$context/image.iid" \
      --build-arg "BASE=$BASE" --build-arg "FROZEN_SOURCE=$SHA" \
      --build-arg "PG_PAYLOAD_SHA256=$pg_hash" --build-arg "APT_SNAPSHOT=$snap" "$context"; then
    :
else
    rc=$?
    # Export only exact rows already admitted in the public publisher lock
    # and explicitly identified as absent. No text from BuildKit is forwarded.
    awk -F '\t' '
      NR==FNR {if(FNR>1) rows[$0]=1; next}
      {
        pos = index($0, "PG30_APT_MISSING\t")
        if (pos == 0) next
        line = substr($0, pos + 17)
        n = split(line, a, "\t")
        if (n == 3) {
          key = a[1] FS a[2] FS a[3]
          if (key in rows && !(key in emitted)) { print key; emitted[key]=1 }
        }
      }' "$lock" "$context/build.log" > "$context/missing.tsv"
    if [[ -s $context/missing.tsv ]]; then
        mv -- "$context/missing.tsv" "${PG30_DIAGNOSTICS_FILE%/*}/apt-missing-pins.tsv"
    fi
    # Emit a bounded, strongly typed report of exact Apt plan disagreements;
    # never publish the raw Apt/BuildKit message content.
    awk -F '\t' '
      BEGIN { OFS="\t" }
      NR==FNR { next }
      {
        pos = index($0, "PG30_APT_PLAN\t")
        if (pos == 0) next
        line = substr($0, pos + 14)
        n = split(line, a, "\t")
        if (n == 5 &&
            a[1] ~ /^(remove|outside_lock|binding_mismatch)$/ &&
            a[2] ~ /^[a-z0-9][a-z0-9+.-]{0,127}$/ &&
            a[3] ~ /^(amd64|all|-)$/ &&
            a[4] ~ /^(-|[0-9][0-9A-Za-z.+:~_-]{0,127})$/ &&
            a[5] ~ /^(-|[0-9][0-9A-Za-z.+:~_-]{0,127})$/) {
          key = a[1] FS a[2] FS a[3] FS a[4] FS a[5]
          if (!(key in rows) && ++cnt <= 96) print key
          rows[key]=1
        }
      }' "$lock" "$context/build.log" > "$context/plan-conflicts.tsv"
    if [[ -s $context/plan-conflicts.tsv ]]; then
        mv -- "$context/plan-conflicts.tsv" "${PG30_DIAGNOSTICS_FILE%/*}/apt-plan-conflicts.tsv"
    fi
    exit "$rc"
fi
printf 'pg_fixture_image_id=%s\n' "$(cat "$context/image.iid")"
