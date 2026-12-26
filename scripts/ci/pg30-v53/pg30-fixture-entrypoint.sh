#!/usr/bin/env bash
# Test image only. The only runtime database started is the fresh owned one.
set -Eeuo pipefail
stage=entrypoint
note() { printf 'PG30_FIXTURE_BOOT:%s\n' "$1" >&2; }
refuse() { printf 'PG30_FIXTURE_REFUSED:%s\n' "$stage" >&2; exit 2; }
on_error() { printf 'PG30_FIXTURE_REFUSED:%s\n' "$stage" >&2; exit "$1"; }
trap 'on_error "$?"' ERR
export PATH=/opt/imboy/runtime/postgresql/bin:/usr/sbin:/usr/bin:/sbin:/bin
export LD_LIBRARY_PATH=/opt/imboy/runtime/postgresql/lib
[[ "${PGDATA:-}" == /var/lib/postgresql/data && "${POSTGRES_USER:-}" == pg30_bootstrap &&
   "${POSTGRES_DB:-}" == imboy_pg30_isolated &&
   "${POSTGRES_PASSWORD:-}" =~ ^[0-9a-f]{48}$ && "${1:-}" == postgres ]] || refuse
note entrypoint_admitted
if [[ $(id -u) == 0 ]]; then
    stage=privilege_drop
    note "$stage"
    install -d -m 0700 -o pg30_fixture -g pg30_fixture "$PGDATA"
    exec setpriv --reuid=pg30_fixture --regid=pg30_fixture --init-groups "$0" "$@"
fi
stage=non_root_admitted
note "$stage"
# The published host address is loopback, but the Docker bridge presents the
# runner's connection to postgres via its own gateway. Admit ONLY that IPv4
# address (never the subnet) and only the known synthetic DBs and login roles.
stage=owned_bridge_gateway_unverified
route_hex=$(awk 'NR>1 && $2=="00000000" && $4=="0003" && $8=="00000000" { print $3 }' /proc/net/route)
[[ $route_hex =~ ^[0-9A-F]{8}$ ]] || refuse
a=$((16#${route_hex:6:2}))
b=$((16#${route_hex:4:2}))
c=$((16#${route_hex:2:2}))
d=$((16#${route_hex:0:2}))
(( a == 10 || (a == 172 && b >= 16 && b <= 31) || (a == 192 && b == 168) )) || refuse
bootstrap_hba="host postgres,imboy_pg30_isolated pg30_bootstrap $a.$b.$c.$d/32 scram-sha-256"
app_hba="host imboy_pg30_isolated imboy,pg30_role_projection,pg30_owner_reader,pg30_owner_writer $a.$b.$c.$d/32 scram-sha-256"
if [[ ! -e "$PGDATA/PG_VERSION" ]]; then
    stage=initdb_started
    note "$stage"
    [[ -z $(find "$PGDATA" -mindepth 1 -print -quit) ]] || refuse
    umask 077
    password_file=$(mktemp /tmp/pg30-init-password.XXXXXXXX)
    trap 'rm -f -- "$password_file"' EXIT
    printf '%s\n' "$POSTGRES_PASSWORD" > "$password_file"
    initdb -D "$PGDATA" --username="$POSTGRES_USER" --pwfile="$password_file" \
        --auth-local=trust --auth-host=scram-sha-256 --encoding=UTF8 --locale=C.UTF-8
    rm -f -- "$password_file"
    trap - EXIT
    stage=owned_bridge_hba_binding
    printf '%s\n' "$bootstrap_hba" "$app_hba" >> "$PGDATA/pg_hba.conf"
    note initdb_completed
else
    stage=existing_major_verified
    [[ $(cat "$PGDATA/PG_VERSION") == 18 ]] || refuse
    note "$stage"
fi
stage=owned_bridge_hba_binding
[[ $(grep -Fxc -- "$bootstrap_hba" "$PGDATA/pg_hba.conf") == 1 &&
   $(grep -Fxc -- "$app_hba" "$PGDATA/pg_hba.conf") == 1 ]] || refuse
unset POSTGRES_PASSWORD
stage=postgres_exec
note "$stage"
exec "$@" -c track_commit_timestamp=on
