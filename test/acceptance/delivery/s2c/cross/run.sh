#!/usr/bin/env bash
# Run after compiling the Backend candidate and the Journal test profile.
set -euo pipefail
: "${BACKEND_EBIN:?}" "${JOURNAL_CHECKOUT:?}"
suite=$(cd "$(dirname "$0")" && pwd)
root=$(cd "$JOURNAL_CHECKOUT" && pwd)
tmp=$(mktemp -d)
cleanup() {
    if [[ -f "$tmp/pg/postmaster.pid" ]]; then "$PG_BIN/pg_ctl" -D "$tmp/pg" -m fast -w stop >/dev/null; fi
    rm -rf -- "$tmp"
}
trap cleanup EXIT
if [[ -n "${PG_BIN:-}" ]]; then
    : "${BACKEND_DIR:?full Backend candidate checkout}"
    export S223_PG_PORT=18145
    "$PG_BIN/initdb" -D "$tmp/pg" -U test --auth=trust --no-locale -E UTF8 >"$tmp/init.log"
    "$PG_BIN/pg_ctl" -D "$tmp/pg" -o "-p $S223_PG_PORT -k '' -h 127.0.0.1" -l "$tmp/postgres.log" -w start
    export S223_SCHEMA="$suite/fixture.sql"
    export S223_MIGRATION="$(cd "$BACKEND_DIR" && pwd)/priv/migrations/00000321_s2c_delete_tombstone.up.sql"
    "$PG_BIN/postgres" --version
else
    unset S223_PG_PORT
fi
mkdir -p "$tmp/data" "$tmp/beam"
export ERL_LIBS="${ERL_LIBS:+$ERL_LIBS:}$root/_build/test/lib"
erlc +debug_info -o "$tmp/beam" "$suite/s2c_backend_ra_checks.erl"
S223_STORE="$tmp/data" erl +S 2 -noshell -pa "$BACKEND_EBIN" "$tmp/beam" "$root/_build/test/lib/imboy_journal/test" -eval '
  try ok=s2c_backend_ra_checks:run(os:getenv("S223_STORE")),halt(0)
  catch C:R:S->io:format("~p ~p ~p~n",[C,R,S]),halt(1) end.'
