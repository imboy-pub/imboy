#!/usr/bin/env bash
# Test image only. The only runtime database started is the fresh owned one.
set -euo pipefail
export PATH=/opt/imboy/runtime/postgresql/bin:/usr/sbin:/usr/bin:/sbin:/bin
export LD_LIBRARY_PATH=/opt/imboy/runtime/postgresql/lib
[[ "${PGDATA:-}" == /var/lib/postgresql/data && "${POSTGRES_USER:-}" == pg30_bootstrap &&
   "${POSTGRES_DB:-}" == imboy_pg30_isolated &&
   "${POSTGRES_PASSWORD:-}" =~ ^[0-9a-f]{48}$ && "${1:-}" == postgres ]]
if [[ $(id -u) == 0 ]]; then
    install -d -m 0700 -o pg30_fixture -g pg30_fixture "$PGDATA"
    exec setpriv --reuid=pg30_fixture --regid=pg30_fixture --init-groups "$0" "$@"
fi
if [[ ! -e "$PGDATA/PG_VERSION" ]]; then
    [[ -z $(find "$PGDATA" -mindepth 1 -print -quit) ]]
    umask 077
    password_file=$(mktemp /tmp/pg30-init-password.XXXXXXXX)
    trap 'rm -f -- "$password_file"' EXIT
    printf '%s\n' "$POSTGRES_PASSWORD" > "$password_file"
    initdb -D "$PGDATA" --username="$POSTGRES_USER" --pwfile="$password_file" \
        --auth-local=trust --auth-host=scram-sha-256 --encoding=UTF8 --locale=C.UTF-8
    rm -f -- "$password_file"
    trap - EXIT
else
    [[ $(cat "$PGDATA/PG_VERSION") == 18 ]]
fi
unset POSTGRES_PASSWORD
exec "$@"
