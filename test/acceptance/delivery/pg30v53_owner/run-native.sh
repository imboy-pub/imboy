#!/usr/bin/env bash
# Isolated native x64 OWN protocol acceptance only. Does not invoke PG30 formal/long controllers.
set -Eeuo pipefail
umask 077
self=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd -P)
[[ $# == 7 ]] || { echo 'usage: run-native.sh ROOT BLUE_RELEASE GREEN_RELEASE BLUE_WORK PG_PREFIX LEGACY_SRC OUT' >&2; exit 2; }
root=$(realpath -e -- "$1"); blue=$(realpath -e -- "$2"); green=$(realpath -e -- "$3")
work=$(realpath -e -- "$4"); pg=$(realpath -e -- "$5"); oldsrc=$(realpath -e -- "$6"); out="$7"
[[ $(uname -s):$(uname -m) == Linux:x86_64 && ${GITHUB_ACTIONS:-} == true && ${RUNNER_OS:-} == Linux && ${RUNNER_ARCH:-} == X64 ]]
[[ $(id -u) != 0 && "$root" == /home/runner/work/_temp/pg30-v53-KFoEKjF0 ]]
[[ "$blue" == "$root/blue-build/backend" && "$green" == "$root/backend-out/backend" && "$work" == "$root/blue-build/work/imboy" ]]
[[ "$pg" == /opt/imboy/runtime/postgresql && "$oldsrc" == "$root/own-legacy-src" && "$out" == "$root/own-native" && ! -e "$out" && ! -L "$out" ]]
[[ ! -L "$root" && -O "$root" && -d "$root/otp/bin" ]]
# A 12-second process suspension is only allowed for OWN-14 on our newly created PG.
# The formal 1800-second outage controller is deliberately not called.
unset PGHOST PGHOSTADDR PGPORT PGDATABASE PGUSER PGPASSWORD PGOPTIONS PGSERVICE PGSERVICEFILE ERL_LIBS
export PATH="$root/otp/bin:$pg/bin:$PATH" LD_LIBRARY_PATH="$pg/lib" IMBOYENV=test
export ERL_FLAGS="+S 2:2 +A 2" ERL_CRASH_DUMP=/dev/null
# Public diagnostics contain only fixed stage names, command names and rc/line;
# never publish shell traces, SQL errors, credentials or private fixture logs.
diag="$root/evidence/own-stage.tsv"
[[ ! -e "$diag" && ! -L "$diag" && -O "$root/evidence" ]]
printf 'stage\tstatus\tcode\tline\n' > "$diag"
stage=entry
trap 'rc=$?; printf "%s\tFAIL\t%s\t%s\n" "$stage" "$rc" "$LINENO" >> "$diag"' ERR
mark() {
    stage=$1
    printf '%s\tSTART\t0\t0\n' "$stage" >> "$diag"
}
mark runtime_commands
for tool in python3 openssl postgres initdb pg_ctl createdb psql pg_isready erlc erl escript timeout sha256sum; do
    if ! command -v "$tool" >/dev/null; then
        printf 'missing_%s\tFAIL\t127\t0\n' "$tool" >> "$diag"
        exit 127
    fi
done
getent passwd "$(id -u)" >/dev/null
python3 --version
mark frozen_source
[[ $(postgres --version) == 'postgres (PostgreSQL) 18.7' ]]
[[ $(awk '/^dep_imboy_journal = / {print $NF}' "$work/include/deps.mk") == 0227e190929ac032f775ee416661b846ae1cec7c ]]
mkdir -m 700 "$out"
mark verify_release
# Verify each built release at entry; never compile any candidate production BEAM in a test.
for release in "$blue" "$green"; do
  (cd "$release" && sha256sum --quiet -c BUILD_FILES.sha256)
done
mark verify_source_metadata
python3 - "$self/frozen-identity.json" "$blue" "$green" <<'PY'
import json, pathlib, sys
pin=json.load(open(sys.argv[1]))
for slot, path in zip(("blue", "green"), map(pathlib.Path, sys.argv[2:])):
    src=(path/"delivery-build/source.txt").read_text().splitlines()[0]
    deps=[line.split("\t") for line in (path/"delivery-build/dependency-commits.tsv").read_text().splitlines() if line.startswith("imboy_journal\t")]
    assert src == pin[slot]["source_sha"]
    assert deps == [["imboy_journal",pin["journal_sha"]]]
    assert "PRODUCT_PROFILE=phase1_delivery" in (path/"delivery-build/build.env").read_text().splitlines()
PY
export OWN_BLUE_RELEASE="$blue" OWN_GREEN_RELEASE="$green"
# erl accepts a list of directories, but erlc consumes only one per -pa.
# Repeat the option explicitly to avoid treating the second ebin as a source file.
blue_pa=()
for ebin in "$blue"/lib/*/ebin; do
    [[ -d "$ebin" ]]
    blue_pa+=(-pa "$ebin")
done
[[ ${#blue_pa[@]} -gt 2 ]]
export OWN_CURRENT_JOURNAL_BEAM
OWN_CURRENT_JOURNAL_BEAM=$(printf '%s\n' "$blue"/lib/imboy_journal-*/ebin)
[[ -d "$OWN_CURRENT_JOURNAL_BEAM" && "$OWN_CURRENT_JOURNAL_BEAM" != *$'\n'* ]]
# The legacy test release is exact pinned source, prepared on the runner before
# entering this network-disabled process. Compile only legacy test modules.
export OWN_OLD_BEAM="$out/legacy-beam"; mkdir "$OWN_OLD_BEAM"
ra_beam=$(printf '%s\n' "$blue"/lib/ra-*/ebin)
[[ -d "$ra_beam" && "$ra_beam" != *$'\n'* ]]
mark legacy_compile
erlc -Werror -pa "$ra_beam" -o "$OWN_OLD_BEAM" "$oldsrc"/src/*.erl
cp "$oldsrc/src/imboy_journal.app.src" "$OWN_OLD_BEAM/imboy_journal.app"
export M="$work/scripts/ops/migration" LAB_BIN="$pg/bin"
# Expected schema head follows the rehearsed backend corpus (single source of
# truth mirrors scripts/ci/pg30-v53/migration_expectation.py); a unified-tree
# corpus yields 414, the legacy V5.3 corpus yields 413. Fail closed otherwise.
expected_migration=$(printf '%s\n' "$work"/priv/migrations/*.up.sql | sed 's#.*/##; s#_.*##' | sort | tail -1)
[[ "$expected_migration" =~ ^[0-9]{8}$ ]]
expected_migration=$((10#$expected_migration))
cd "$out"
case_dir='' pg_pid='' stopped=0
# Every PID is selected from the exact new postmaster tree inside the isolated container.
resume_fixture() {
    if [[ "$stopped" == 1 && -f "$case_dir/stopped-pids" ]]; then
        python3 -B "$self/fixture_pause.py" resume "$case_dir/data" "$pg/bin/postgres" "$pg_pid" "$case_dir/stopped-pids"
        stopped=0
    fi
}
cleanup_pg() {
    if [[ -n "$case_dir" && -d "$case_dir/data" && -f "$case_dir/data/postmaster.pid" ]]; then
        if [[ "$stopped" == 1 && -n "$pg_pid" && -e "/proc/$pg_pid/cwd" &&
              $(readlink -f "/proc/$pg_pid/cwd") == "$case_dir/data" ]]; then
            resume_fixture || true
        fi
        pg_ctl -D "$case_dir/data" -m fast -w stop > "$case_dir/pg-cleanup.private.log" 2>&1
        [[ ! -f "$case_dir/data/postmaster.pid" ]]
        # Remove only our disposable per-case cluster, not logs or receipts.
        [[ "$case_dir" == "$out/"* && -O "$case_dir/data" && ! -L "$case_dir/data" ]]
        rm -rf -- "$case_dir/data" "$case_dir/sock"
    fi
    pg_pid=; stopped=0
}
trap cleanup_pg EXIT
mark check_manifest
(cd "$self" && sha256sum --quiet -c shared.sha256)
case_list=$(python3 - "$self/case-manifest.json" <<'PY'
import json,sys
from pathlib import Path
import hashlib
p=Path(sys.argv[1]);m=json.load(p.open())
for name,c in m.items():
    src=p.parent/"cases"/name/("mix.erl" if name=="coldmix" else "joint.erl")
    assert hashlib.sha256(src.read_bytes()).hexdigest()==c["native_joint_sha256"]
    if name!="coldmix":
        assert hashlib.sha256((src.parent/"client66.erl").read_bytes()).hexdigest()==c["native_client_sha256"]
print("\n".join(m))
PY
)
[[ $(wc -l <<<"$case_list") -eq 17 ]]
printf 'case\texit\tstatus\tlog_sha256\n' > "$out/cases.tsv"
overall=0
while IFS= read -r name; do
    [[ "$name" =~ ^[a-z_]+$ && -d "$self/cases/$name" ]] || exit 2
    mark "case_${name}_setup"
    case_dir="$out/$name"; mkdir -m 700 "$case_dir"
    export OWN_CASE_DIR="$case_dir" OWN_DRIVER_BEAM="$case_dir/driver-beam"
    mkdir "$OWN_DRIVER_BEAM" "$case_dir/run"
    [[ -O "$case_dir" && ! -L "$case_dir" ]]
    if [[ "$name" == coldmix ]]; then
        erlc -Werror -o "$OWN_DRIVER_BEAM" "$self/cases/coldmix/mix.erl"
        (cd "$case_dir/run"; timeout 45s erl +S 2:2 -name v53_coldmix_seed@127.0.0.1 -kernel inet_dist_use_interface "{127,0,0,1}" -noshell "${blue_pa[@]}" -pa "$OWN_DRIVER_BEAM" -eval "ok=mix:run(cold_mix),halt(0).") > "$case_dir/run.private.log" 2>&1 && rc=0 || rc=$?
    else
        # Own a new socket-only cluster per case; no network or existing DB.
        export SOCK="$case_dir/sock" PGHOST="$case_dir/sock" PGPORT=5432 PGUSER=postgres PGDATABASE=imboy_pg30_isolated
        mkdir -m 700 "$SOCK"
        mark "case_${name}_initdb"
        initdb --no-locale --encoding=UTF8 --username=postgres --auth-local=trust --auth-host=reject -D "$case_dir/data" > "$case_dir/initdb.private.log" 2>&1
        # Socket path can exceed OS unix socket path limit if long run name.
        [[ ${#SOCK} -lt 90 ]]
        mark "case_${name}_postgres"
        pg_ctl -D "$case_dir/data" -l "$case_dir/postgres.private.log" -o "-k $SOCK -c listen_addresses='' -p 5432 -c shared_preload_libraries=pg_jieba,timescaledb,pg_stat_statements -c timescaledb.telemetry_level=off -c track_commit_timestamp=on -c max_prepared_transactions=4" -w start
        pg_pid=$(head -1 "$case_dir/data/postmaster.pid"); [[ "$pg_pid" =~ ^[0-9]+$ && "$(readlink -f "/proc/$pg_pid/cwd")" == "$case_dir/data" ]]
        createdb -h "$SOCK" -p 5432 -U postgres imboy_pg30_isolated
        psql -XqAt -v ON_ERROR_STOP=1 <<'SQL' > "$case_dir/identity.txt"
SELECT current_database(),system_identifier FROM pg_control_system();
CREATE ROLE imboy LOGIN SUPERUSER;
ALTER DATABASE imboy_pg30_isolated OWNER TO imboy;
SQL
        psql -XqAt -v ON_ERROR_STOP=1 <<'SQL' > "$case_dir/extensions.txt"
CREATE EXTENSION IF NOT EXISTS pgcrypto;
CREATE EXTENSION IF NOT EXISTS pg_jieba;
CREATE EXTENSION IF NOT EXISTS timescaledb;
CREATE EXTENSION IF NOT EXISTS vector;
CREATE EXTENSION IF NOT EXISTS postgis;
CREATE EXTENSION IF NOT EXISTS pg_trgm;
CREATE EXTENSION IF NOT EXISTS btree_gin;
CREATE EXTENSION IF NOT EXISTS btree_gist;
CREATE EXTENSION IF NOT EXISTS citext;
CREATE EXTENSION IF NOT EXISTS unaccent;
CREATE EXTENSION IF NOT EXISTS intarray;
CREATE EXTENSION IF NOT EXISTS pg_stat_statements;
SQL
        mark "case_${name}_migration"
        PGUSER=imboy IMBOY_DIR="$work" "$root/otp/bin/escript" "$M/drill_migrate.escript" up > "$case_dir/migration.private.log" 2>&1
        [[ $(psql -XqAt -v ON_ERROR_STOP=1 -c "SELECT version||'|'||dirty FROM schema_migrations") == "$expected_migration|false" ]]
        mark "case_${name}_witness"
        psql -XqAt -v ON_ERROR_STOP=1 -f "$M/witness/install.sql" > "$case_dir/install.private.log"
        psql -XqAt -v ON_ERROR_STOP=1 -f "$M/witness/vector_check.sql" > "$case_dir/vector.log"
        grep -q 'witness_vector=OK' "$case_dir/vector.log"
        id=$(psql -XqAt -v ON_ERROR_STOP=1 -c "SELECT system_identifier FROM pg_control_system()")
        [[ "$id" =~ ^[0-9]+$ ]]
        printf 'PG_BINDING database=imboy_pg30_isolated system_identifier=%s migration=%s vector=OK\n' "$id" "$expected_migration" > "$case_dir/pg-binding.log"
        # Exact fixture roles and isolated-only SCRAM, production callback never uses superuser.
        { printf 'local all lab_r,lab_w scram-sha-256\n'; cat "$case_dir/data/pg_hba.conf"; } > "$case_dir/data/pg_hba.new"
        mv "$case_dir/data/pg_hba.new" "$case_dir/data/pg_hba.conf"; pg_ctl -D "$case_dir/data" reload >/dev/null
        for n in w r; do openssl rand -hex 24 | tr -d '\n' > "$SOCK/$n.pass"; done
        w_secret=$(cat "$SOCK/w.pass"); r_secret=$(cat "$SOCK/r.pass")
        [[ "$w_secret" =~ ^[0-9a-f]{48}$ && "$r_secret" =~ ^[0-9a-f]{48}$ ]]
        psql -XqAt -v ON_ERROR_STOP=1 <<SQL
\set pw_w $w_secret
\set pw_r $r_secret
CREATE ROLE lab_w LOGIN NOINHERIT PASSWORD :'pw_w';
CREATE ROLE lab_r LOGIN NOINHERIT PASSWORD :'pw_r';
GRANT imboy_journal_decision_coordinator TO lab_w WITH INHERIT FALSE, SET TRUE;
GRANT imboy_journal_decision_reader TO lab_r WITH INHERIT FALSE, SET TRUE;
CREATE ROLE lab_app LOGIN INHERIT;
GRANT v5_app_runtime TO lab_app;
ALTER ROLE imboy NOSUPERUSER;
GRANT v5_app_runtime TO imboy;
SQL
        unset w_secret r_secret
        if [[ "$name" == held ]]; then
            psql -XqAt -v ON_ERROR_STOP=1 -f "$self/held_seed.sql"
        fi
        (cd "$case_dir/run"; sh "$self/tls.sh" > "$case_dir/tls.private.log" 2>&1)
        mark "case_${name}_compile"
        erlc -Werror "${blue_pa[@]}" -o "$OWN_DRIVER_BEAM" "$self/cases/$name/"*.erl
        export RUN_DIR="$case_dir/run" PG30_TEST_RA_OVERLAY_DIR="$OWN_DRIVER_BEAM"
        mark "case_${name}_run"
        (
          cd "$case_dir/run"
          timeout --kill-after=5s 120s erl +S 2:2 +A 2 -noshell -no_dot_erlang "${blue_pa[@]}" -pa "$OWN_DRIVER_BEAM" -eval "true=joint:run(),halt(0)."
        ) > "$case_dir/run.private.log" 2>&1 &
        beam_pid=$!
        if [[ "$name" == pg_pause ]]; then
            for ((i=0;i<200;i++)); do [[ -f "$case_dir/READY" ]] && break; kill -0 "$beam_pid" 2>/dev/null || break; sleep .1; done
            [[ -f "$case_dir/READY" && "$(readlink -f "/proc/$pg_pid/cwd")" == "$case_dir/data" && "$(readlink -f "/proc/$pg_pid/exe")" == "$pg/bin/postgres" ]]
            pg_isready -h "$SOCK" -p 5432 -t 2 > "$case_dir/probe.before"
            # Stop only the owned postmaster and all its actual backend processes.
            stopped=1
            python3 -B "$self/fixture_pause.py" pause "$case_dir/data" "$pg/bin/postgres" "$pg_pid" "$case_dir/stopped-pids"
            start=$(date +%s)
            set +e; pg_isready -h "$SOCK" -p 5432 -t 2 > "$case_dir/probe.down"; probe_rc=$?; set -e
            [[ "$probe_rc" == 2 ]]
            touch "$case_dir/PG_DOWN"
            for ((i=0;i<50;i++)); do [[ -f "$case_dir/APPENDS_DONE" ]] && break; kill -0 "$beam_pid" 2>/dev/null || break; sleep .2; done
            [[ -f "$case_dir/APPENDS_DONE" ]]
            elapsed=$(($(date +%s)-start)); if ((elapsed<12)); then sleep "$((12-elapsed))"; fi
            resume_fixture
            pg_isready -h "$SOCK" -p 5432 -t 3 > "$case_dir/probe.after"
            printf 'OWN-14 only, isolated_seconds=%s\n' "$(($(date +%s)-start))" > "$case_dir/probe.duration"
            touch "$case_dir/PG_UP"
        fi
        if wait "$beam_pid"; then rc=0; else rc=$?; fi
        cleanup_pg
    fi
    mark "case_${name}_receipt"
    # Never upload the full logs; may contain synthetic secret material.
    : > "$case_dir/result.log"
    if [[ -f "$case_dir/pg-binding.log" ]]; then cat "$case_dir/pg-binding.log" >> "$case_dir/result.log"; fi
    grep -E '^(loaded |BINDING |COMPETE |PARTITIONS |LEASE |ROUND |RENEW |FROZEN |REPLAY |SOURCE |PRELOCK |HELD |DELAYED |REBOOT |BEFORE |AFTER |CRASH |PARTITION |OUTAGE |SNAPSHOT |LEGACY |MIXED |FINISH |cold_mix )' "$case_dir/run.private.log" >> "$case_dir/result.log" || true
    if [[ "$rc" == 0 ]] && python3 - "$self/case-manifest.json" "$name" "$case_dir/result.log" <<'PY'
import json,re,sys
want=json.load(open(sys.argv[1]))[sys.argv[2]]["required_finish"]
assert len(re.findall(want,open(sys.argv[3]).read(),re.M))==1
PY
    then status=PASS; else status=FAIL; overall=2; fi
    sum=$(sha256sum "$case_dir/result.log" | cut -d' ' -f1)
    printf '%s\t%s\t%s\t%s\n' "$name" "$rc" "$status" "$sum" >> "$out/cases.tsv"
    printf 'OWN case %s: %s (rc=%s)\n' "$name" "$status" "$rc"
    case_dir=
done <<< "$case_list"
# Identity-only checker and case verdict are independent of the historical outage.
printf 'formal_pg30=NOT_RUN\nnew_1800s_window=NOT_RUN\n' > "$out/window-verdict.txt"
exit "$overall"
