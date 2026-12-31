#!/usr/bin/env bash
# Configure an immutable, official Ubuntu archive inside the two ephemeral build roots.
set -euo pipefail
snapshot_refuse() { printf 'PG30_SNAPSHOT_REFUSED:%s\n' "$1" >&2; exit 2; }
[[ $# == 2 && $EUID == 0 ]] || snapshot_refuse argument_contract
snapshot=$1
ca=$2
[[ $snapshot =~ ^20[0-9]{6}T[0-9]{6}Z$ && $ca == /etc/apt/pg30-bootstrap-ca.crt ]] ||
    snapshot_refuse argument_contract
# This file contains only public trust anchors. The root-owned file must be
# readable by APT's unprivileged downloader (_apt); never relax its sandbox.
[[ -s $ca && ! -L $ca && $(stat -c '%u:%g:%a' -- "$ca") == 0:0:644 ]] ||
    snapshot_refuse ca_unreadable
[[ $(dpkg --print-architecture) == amd64 ]] || snapshot_refuse architecture_mismatch
[[ -s /usr/share/keyrings/ubuntu-archive-keyring.gpg ]] || snapshot_refuse archive_keyring_missing
# Override the package source list entirely. No rolling, PPA or mirror fallback.
install -d -m 755 /etc/apt/pg30-empty-sources
cat > /etc/apt/pg30-official.sources <<EOF
Types: deb
URIs: https://snapshot.ubuntu.com/ubuntu/$snapshot/
Suites: noble noble-updates noble-security
Components: main universe restricted multiverse
Architectures: amd64
Signed-By: /usr/share/keyrings/ubuntu-archive-keyring.gpg
EOF
cat > /etc/apt/apt.conf.d/99-pg30-official-snapshot <<'EOF'
Dir::Etc::sourcelist "/etc/apt/pg30-official.sources";
Dir::Etc::sourceparts "/etc/apt/pg30-empty-sources";
Acquire::https::snapshot.ubuntu.com::CaInfo "/etc/apt/pg30-bootstrap-ca.crt";
Acquire::Retries "5";
Acquire::https::Timeout "120";
Acquire::http::Timeout "120";
Acquire::AllowInsecureRepositories "false";
Acquire::AllowDowngradeToInsecureRepositories "false";
APT::Get::AllowUnauthenticated "false";
EOF
# These roots never install host services. Package signature/date validation
# remains unmodified (especially Valid-Until) and fetch errors fail closed.
printf '#!/bin/sh\nexit 101\n' > /usr/sbin/policy-rc.d
chmod 755 /usr/sbin/policy-rc.d
rm -f -- /var/lib/apt/lists/*_InRelease /var/lib/apt/lists/*_Packages*
apt-get --error-on=any update
