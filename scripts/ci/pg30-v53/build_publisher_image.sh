#!/usr/bin/env bash
# Prepare only the deterministically pinned publisher base, no native source compile.
set -euo pipefail
umask 077
[[ $# == 1 && ${GITHUB_ACTIONS:-} == true && ${RUNNER_OS:-} == Linux && ${RUNNER_ARCH:-} == X64 ]]
BASE=$1
self=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd -P)
[[ $BASE =~ ^docker[.]io/library/ubuntu@sha256:[0-9a-f]{64}$ &&
   $(docker image inspect --format '{{.Os}}/{{.Architecture}}' "$BASE") == linux/amd64 ]]
snap=${PG30_APT_SNAPSHOT:?}
[[ $snap =~ ^20[0-9]{6}T[0-9]{6}Z$ && -O ${RUNNER_TEMP:?} ]]
context=$(mktemp -d "$RUNNER_TEMP/pg30-publisher-root.XXXXXXXX")
# Public preinstalled root store is used for TLS bootstrap only. Ubuntu's
# independent archive signature chain is validated by the pinned base keyring.
cp -L -- /etc/ssl/certs/ca-certificates.crt "$context/bootstrap-ca.crt"
cp -- "$self/configure_ubuntu_snapshot.sh" "$context/"
cat > "$context/Dockerfile" <<'EOF'
ARG BASE
FROM $BASE
ARG APT_SNAPSHOT
LABEL org.imboy.pg30.apt-snapshot="$APT_SNAPSHOT"
SHELL ["/bin/bash", "-euo", "pipefail", "-c"]
COPY --chown=0:0 --chmod=0644 bootstrap-ca.crt /etc/apt/pg30-bootstrap-ca.crt
COPY configure_ubuntu_snapshot.sh /tmp/pg30-configure-ubuntu.sh
RUN bash /tmp/pg30-configure-ubuntu.sh "$APT_SNAPSHOT" /etc/apt/pg30-bootstrap-ca.crt &&\
    export DEBIAN_FRONTEND=noninteractive && \
    apt-get -y install --no-install-recommends \
    build-essential make pkg-config curl ca-certificates git perl jq file \
    bison flex m4 autoconf automake libtool cmake libncurses-dev libreadline-dev \
    libssl-dev zlib1g-dev libicu-dev libxml2-dev uuid-dev libgeos-dev libproj-dev \
    libjson-c-dev libprotobuf-c-dev protobuf-c-compiler protobuf-compiler \
    libpcre2-dev liblz4-dev libzstd-dev libedit-dev xsltproc unzip xz-utils bzip2 \
    libsctp-dev libpam0g-dev libsystemd-dev libcrypt-dev libtirpc-dev \
    nginx imagemagick fonts-dejavu-core iproute2 rsync && \
    rm -f /tmp/pg30-configure-ubuntu.sh
EOF
docker build --platform linux/amd64 --pull=false --progress=plain --iidfile "$context/image.iid" \
    --build-arg "BASE=$BASE" --build-arg "APT_SNAPSHOT=$snap" "$context" >&2
cat -- "$context/image.iid"
