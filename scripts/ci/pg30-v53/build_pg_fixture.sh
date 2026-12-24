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
SHA=d875dcc3207e6565f03badc709eccdaf1f2372eb
TREE=79ed7a17848c596e68576e3d58013fe969c824de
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
for pair in "SOURCE_SHA=$SHA" "ARCH=x86_64" "OS_ID=ubuntu" "OS_VERSION_ID=24.04" "PG_VERSION=18.7" "MIGRATION_HEAD=397"; do
    field=${pair%%=*}
    [[ $(payload_value "$PAYLOAD/metadata/release.env" "$field") == "${pair#*=}" ]]
done
PG="$PAYLOAD/payload/postgresql"
payload_verify_hashes "$PG" FILES.sha256
pg_hash=$(sha256sum "$PG/FILES.sha256" | cut -d ' ' -f 1)
[[ $(payload_value "$PAYLOAD/metadata/release.env" PG_PAYLOAD_SHA256) == "$pg_hash" ]]
cmp "$PAYLOAD/metadata/upstream-native-pins.json" "$REPO/scripts/ci/native-eunit-pins.json"
[[ -d "${RUNNER_TEMP:?}" && -O $RUNNER_TEMP ]]
context=$(mktemp -d "$RUNNER_TEMP/pg30-v53-image.XXXXXXXX")
mkdir -m 700 "$context/pg"
# Explicit runnable subset, never whole host prefix or any data/secrets/logs.
for sub in bin lib share; do cp -a -- "$PG/$sub" "$context/pg/"; done
payload_check_tree "$context/pg"
cp -- "$PAYLOAD/metadata/host-runtime-packages.tsv" "$context/packages.tsv"
cp -- "$REPO/deploy/native-shell/tools/lib-host-packages.sh" "$context/"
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
LABEL org.imboy.pg30.source="${FROZEN_SOURCE}" org.imboy.pg30.pg-payload-sha256="${PG_PAYLOAD_SHA256}"
SHELL ["/bin/bash", "-euo", "pipefail", "-c"]
COPY packages.tsv lib-host-packages.sh /tmp/pg30-build/
RUN printf '#!/bin/sh\nexit 101\n' > /usr/sbin/policy-rc.d && chmod 755 /usr/sbin/policy-rc.d && \
    payload_die() { echo "$*" >&2; exit 2; }; \
    payload_need() { command -v "$1" >/dev/null || payload_die "missing tool $1"; }; \
    source /tmp/pg30-build/lib-host-packages.sh; \
    HOST_NATIVE_ARCH=$(dpkg --print-architecture); [[ $HOST_NATIVE_ARCH == amd64 ]]; \
    host_load_lock /tmp/pg30-build/packages.tsv; \
    apt-get update; export DEBIAN_FRONTEND=noninteractive; \
    apt-get -s install --no-install-recommends "${HOST_LOCK_SPECS[@]}" > /tmp/pg30-build/apt-plan; \
    host_validate_apt_plan /tmp/pg30-build/apt-plan; \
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
# No build until user-authorized next job. Uses only signed Ubuntu apt and optional exact snapshot;
# no package pins fall back to 'latest'. An unavailable exact package fails closed.
printf 'local_fixture_image_context=%s\n' "$context"
pg30_mark "$stage" PASS 0 ok
stage=''
pg30_capture fixture_image "$context/build.log" \
    docker build --platform linux/amd64 --pull=false --iidfile "$context/image.iid" \
      --build-arg "BASE=$BASE" --build-arg "FROZEN_SOURCE=$SHA" \
      --build-arg "PG_PAYLOAD_SHA256=$pg_hash" "$context"
printf 'pg_fixture_image_id=%s\n' "$(cat "$context/image.iid")"
