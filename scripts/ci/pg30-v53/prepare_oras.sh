#!/usr/bin/env bash
set -euo pipefail
[[ "${ORAS_ARCHIVE:?}" =~ ^[a-f0-9]{64}$ ]]
curl -q -fsSL --proto '=https' --proto-redir '=https' --max-time 90 --max-filesize 50000000 \
  https://github.com/oras-project/oras/releases/download/v1.5.0/oras_1.5.0_linux_amd64.tar.gz -o "${RUNNER_TEMP:?}/oras.tgz"
printf '%s  %s\n' "$ORAS_ARCHIVE" "${RUNNER_TEMP:?}/oras.tgz" | sha256sum -c -
tar -xOf "${RUNNER_TEMP:?}/oras.tgz" oras > "${RUNNER_TEMP:?}/pg30-oras"
chmod 700 "${RUNNER_TEMP:?}/pg30-oras"
