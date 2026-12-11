#!/usr/bin/env bash
# Run from the package root with a built Backend or the focused BEAM build.
set -euo pipefail
: "${TEST_PG_PORT:=18144}" "${BACKEND_EBIN:?Backend beam directory}" "${PG_BIN:?PostgreSQL 18 bin directory}"
export TEST_PG_PORT
work=$(mktemp -d)
"$PG_BIN/initdb" -D "$work/data" -A trust -U test --no-locale -E UTF8 > "$work/init.log"
"$PG_BIN/pg_ctl" -D "$work/data" -o "-p $TEST_PG_PORT -k '' -h 127.0.0.1" -l "$work/postgres.log" -w start
trap '"$PG_BIN/pg_ctl" -D "$work/data" -w stop >/dev/null; rm -rf -- "$work"' EXIT
"$PG_BIN/postgres" --version
erlc +debug_info -o "$work" "$(dirname "$0")/s2c_device_pg_tests.erl"
erl +S 2 -noshell -pa "$BACKEND_EBIN" "$work" -eval 'halt(case eunit:test(s2c_device_pg_tests,[verbose]) of ok->0;_->1 end).'
