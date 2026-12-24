#!/usr/bin/env bash
# Configure an immutable, official Ubuntu archive inside the two ephemeral build roots.
set -euo pipefail
[[ $# == 2 && $EUID == 0 ]] || exit 2
snapshot=$1
ca=$2
[[ $snapshot =~ ^20[0-9]{6}T[0-9]{6}Z$ && $ca == /etc/apt/pg30-bootstrap-ca.crt && -s $ca && ! -L $ca ]]
[[ $(dpkg --print-architecture) == amd64 ]]
[[ -s /usr/share/keyrings/ubuntu-archive-keyring.gpg ]]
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
Acquire::Retries "2";
Acquire::https::Timeout "35";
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
