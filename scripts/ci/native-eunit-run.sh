#!/usr/bin/env bash
# Own every disposable service and private fixture. Final command is unfiltered.
set -euo pipefail
umask 077
[[ ${NATIVE_EPHEMERAL_KEYS_APPROVED:-false} == true ]] || { echo 'Disposable Garage fixture-key approval required; no service or key created'; exit 2; }
[[ ${GITHUB_ACTIONS:-} == true ]] || { echo 'Requires approved GitHub runner'; exit 2; }
python3 test/scripts/native_eunit_env_test.py
: "${NATIVE_CI_ROOT:?}" "${NATIVE_CI_ARTIFACTS:?}" "${GITHUB_RUN_ID:?}" "${GITHUB_RUN_ATTEMPT:?}" "${RUNNER_TEMP:?}"
[[ "$GITHUB_RUN_ID" =~ ^[0-9]+$ && "$GITHUB_RUN_ATTEMPT" =~ ^[0-9]+$ ]] || exit 2
EXPECTED_ROOT="${RUNNER_TEMP%/}/imboy-native-${GITHUB_RUN_ID}-${GITHUB_RUN_ATTEMPT}"
[[ "$NATIVE_CI_ROOT" == "$EXPECTED_ROOT" && -d "$NATIVE_CI_ROOT" && ! -L "$NATIVE_CI_ROOT" ]] || { echo 'Unowned native root path'; exit 2; }
REPO=$(pwd)
source "$NATIVE_CI_ROOT/activate.sh"
OTP_ROOT="$(erl -noshell -eval 'io:format("~s",[code:root_dir()]), halt().')"
OTP_VERSION="$(tr -d '\r\n' < "$OTP_ROOT/releases/29/OTP_VERSION")"
ERTS_VERSION="$(erl -noshell -eval 'io:format("~s",[erlang:system_info(version)]), halt().')"
[[ "$OTP_VERSION" == "29.2.1" && "$ERTS_VERSION" == "17.1.4" ]] || {
  echo "Native acceptance requires OTP 29.2.1 / ERTS 17.1.4; got OTP $OTP_VERSION / ERTS $ERTS_VERSION" >&2
  exit 2
}
printf 'OTP_VERSION=%s\nERTS_VERSION=%s\n' "$OTP_VERSION" "$ERTS_VERSION" > "$NATIVE_CI_ARTIFACTS/runtime-version.txt"
PRIVATE="$NATIVE_CI_ROOT/private"
mkdir -m 700 "$PRIVATE" "$PRIVATE/beams" "$PRIVATE/uid-xml"
printf '%s:%s\n' "$GITHUB_RUN_ID" "$GITHUB_RUN_ATTEMPT" > "$PRIVATE/.native-ci-owner"
export PGDATA="$PRIVATE/pgdata" PGHOST=127.0.0.1 PGPORT=55432 PGUSER=imboy_ci PGPASSWORD=''
export GARAGE_CONFIG_FILE="$PRIVATE/garage.toml" RUST_LOG=error
PG_STARTED=0
GPID=''
PROOF_PID=''
cleanup() {
  local rc=$?
  trap - EXIT
  set +e # Every disposal step must run even if earlier diagnostics fail.
  if [[ -n "$PROOF_PID" ]]; then
    touch "$W601_PROOF_QUEUE/stop"
    wait "$PROOF_PID" || rc=1
  fi
  if [[ -n "$GPID" ]]; then kill -TERM "$GPID" 2>/dev/null || true; wait "$GPID" 2>/dev/null || true; fi
  if [[ "$PG_STARTED" == 1 ]]; then pg_ctl -D "$PGDATA" -m fast -w stop || rc=1; fi
  # Copy only selected service diagnostics after masking generated credentials.
  python3 - "$PRIVATE" "$NATIVE_CI_ARTIFACTS" <<'PY_CLEAN'
import os,pathlib,sys
private,out=map(pathlib.Path,sys.argv[1:])
secrets=[os.environ.get(n,'') for n in ('W202_GARAGE_ACCESS_KEY',
                                    'W202_GARAGE_SECRET_KEY',
                                    'NATIVE_GARAGE_RPC_SECRET')]
for pattern in ('postgres.log','garage-server.log','migrate-*.log'):
 for source in private.glob(pattern):
  text=source.read_text(errors='replace')
  for secret in secrets:
   if secret: text=text.replace(secret,'[REDACTED_SYNTHETIC_CREDENTIAL]')
  (out/source.name).write_text(text)
PY_CLEAN
  [[ $? == 0 ]] || { [[ "$rc" != 0 ]] || rc=1; }
  # Refuse arbitrary recursive deletion: exact job path, non-symlink directory,
  # and marker created by this invocation are all required. sudo handles the
  # narrowly owned root-written EUnit XML without widening permissions.
  private_deleted=false
  if [[ "$PRIVATE" == "$EXPECTED_ROOT/private" && -d "$PRIVATE" && ! -L "$PRIVATE" && -f "$PRIVATE/.native-ci-owner" ]] &&
     [[ "$(cat "$PRIVATE/.native-ci-owner")" == "$GITHUB_RUN_ID:$GITHUB_RUN_ATTEMPT" ]]; then
    if sudo -n rm -rf --one-file-system -- "$PRIVATE" && [[ ! -e "$PRIVATE" ]]; then
      private_deleted=true
    else
      [[ "$rc" != 0 ]] || rc=1
    fi
  else
    echo 'Private resource ownership check failed; refusing deletion' >&2
    [[ "$rc" != 0 ]] || rc=1
  fi
  unset W202_GARAGE_ACCESS_KEY W202_GARAGE_SECRET_KEY NATIVE_GARAGE_RPC_SECRET IMBOY_TEST_ACCESS IMBOY_TEST_SECRET ROOT_ENV
  printf 'cleanup_exit=%s\nprivate_directory_deleted=%s\n' "$rc" "$private_deleted" > "$NATIVE_CI_ARTIFACTS/service-cleanup.txt"
  # Never upload private configs, key files, XML or database directories.
  exit "$rc"
}
trap cleanup EXIT
trap 'exit 130' INT
trap 'exit 143' TERM
initdb -D "$PGDATA" --username="$PGUSER" --encoding=UTF8 --locale=C.UTF-8 --auth-local=trust --auth-host=trust > "$PRIVATE/initdb.log"
PG_STARTED=1
pg_ctl -D "$PGDATA" -l "$PRIVATE/postgres.log" -o "-h 127.0.0.1 -p $PGPORT -c unix_socket_directories='' -c shared_preload_libraries=pg_jieba,timescaledb,pg_stat_statements -c timescaledb.telemetry_level=off -c max_connections=160 -c timezone=UTC -c log_timezone=UTC -c fsync=on -c synchronous_commit=on" -w start
export NATIVE_GARAGE_RPC_SECRET="$(openssl rand -hex 32)"
python3 - "$PRIVATE" <<'PY'
import os,pathlib,sys
p=pathlib.Path(sys.argv[1]); (p/'garage.toml').write_text(f'''metadata_dir = "{p}/meta"
data_dir = "{p}/data"
db_engine = "sqlite"
replication_factor = 1
rpc_bind_addr = "127.0.0.1:3901"
rpc_public_addr = "127.0.0.1:3901"
rpc_secret = "{os.environ['NATIVE_GARAGE_RPC_SECRET']}"
[s3_api]
s3_region = "garage"
api_bind_addr = "127.0.0.1:3900"
root_domain = ".s3.garage.localhost"
''')
PY
garage server --single-node > "$PRIVATE/garage-server.log" 2>&1 & GPID=$!
ready=0
for _ in $(seq 1 100); do
  if garage status > "$PRIVATE/garage-status.log" 2>&1; then ready=1; break; fi
  kill -0 "$GPID" || { echo 'Garage exited; private log retained'; exit 1; }
  sleep 0.1
done
[[ "$ready" == 1 ]] || { echo 'Garage readiness failed'; exit 1; }
export W202_GARAGE_BUCKET=synthetic-enterprise-assets W202_GARAGE_ENDPOINT=http://127.0.0.1:3900 W202_GARAGE_REGION=garage
export IMBOY_GARAGE_ENDPOINT="$W202_GARAGE_ENDPOINT"
export IMBOY_GARAGE_BUCKET="$W202_GARAGE_BUCKET"
export IMBOY_GARAGE_PUBLIC_BUCKET=synthetic-enterprise-public
export IMBOY_GARAGE_PUBLIC_BASE_URL="$W202_GARAGE_ENDPOINT"
export IMBOY_ATTACHMENT_REGISTRY_FROM_GARAGE=true
garage bucket create "$W202_GARAGE_BUCKET" > "$PRIVATE/garage-bucket.log" 2>&1
garage bucket create "$IMBOY_GARAGE_PUBLIC_BUCKET" > "$PRIVATE/garage-public-bucket.log" 2>&1
garage key create native-ci-rw > "$PRIVATE/garage-key.log" 2>&1
python3 - "$PRIVATE" <<'PY'
import pathlib,re,shlex,sys
p=pathlib.Path(sys.argv[1]); text=(p/'garage-key.log').read_text()
a=re.search(r'^Key ID:\s*(\S+)',text,re.M); s=re.search(r'^Secret key:\s*(\S+)',text,re.M)
assert a and s, 'Cannot parse private Garage key output'
(p/'garage-key.env').write_text('export W202_GARAGE_ACCESS_KEY='+shlex.quote(a[1])+'\nexport W202_GARAGE_SECRET_KEY='+shlex.quote(s[1])+'\n')
PY
source "$PRIVATE/garage-key.env"
garage bucket allow "$W202_GARAGE_BUCKET" --read --write --key native-ci-rw > "$PRIVATE/garage-allow.log" 2>&1
garage bucket allow "$IMBOY_GARAGE_PUBLIC_BUCKET" --read --write --key native-ci-rw > "$PRIVATE/garage-public-allow.log" 2>&1
export IMBOY_TEST_ENDPOINT="$W202_GARAGE_ENDPOINT" IMBOY_TEST_ACCESS="$W202_GARAGE_ACCESS_KEY" IMBOY_TEST_SECRET="$W202_GARAGE_SECRET_KEY"
export IMBOY_GARAGE_ACCESS_KEY="$W202_GARAGE_ACCESS_KEY" IMBOY_GARAGE_SECRET_KEY="$W202_GARAGE_SECRET_KEY"

prepare_database() {
  # Ordinary app fixtures are not V5-admitted slot databases. Keep the V5
  # namespace reserved so safe_connect never mistakes these bases for a slot.
  # 普通应用夹具不是 V5 准入槽库；保留 V5 命名空间，避免误触连接守卫。
  export PGDATABASE="imboy_chain_ci_${GITHUB_RUN_ID}_${GITHUB_RUN_ATTEMPT}_$1"
  createdb -T template0 --encoding=UTF8 --locale=C.UTF-8 "$PGDATABASE"
  for ext in pgcrypto pg_jieba timescaledb vector postgis pg_trgm btree_gin btree_gist citext unaccent intarray pg_stat_statements; do
    psql -X -v ON_ERROR_STOP=1 -q -c "CREATE EXTENSION $ext"
  done
  escript scripts/ops/migration/drill_migrate.escript up > "$PRIVATE/migrate-$1.log" 2>&1
  export W403_CONFIG_PATH="$PRIVATE/sys-$1.config" W403_RESOURCE_MANIFEST="$PRIVATE/manifest-$1.json"
  python3 - "$REPO" <<'PY'
import json,os,pathlib,subprocess,sys
root=pathlib.Path(sys.argv[1]); text=(root/'config/sys.config.example').read_text()
for original, count in [('username => "imboy_user"',2),('password => "abc54321"',2),('database => "imboy_v1"',2),('port => 4323',2)]:
 assert text.count(original)==count, 'Configuration shape changed: '+original
text=text.replace('username => "imboy_user"','username => "imboy_ci"').replace('password => "abc54321"','password => ""').replace('database => "imboy_v1"','database => '+json.dumps(os.environ['PGDATABASE'])).replace('port => 4323','port => 55432')
pathlib.Path(os.environ['W403_CONFIG_PATH']).write_text(text)
db=os.environ['PGDATABASE']; marker='imboy-native-eunit:ordinary-base:'+db
subprocess.run(['psql','-X','-v','ON_ERROR_STOP=1','-q','-c',
                'COMMENT ON DATABASE "'+db+'" IS '+"'"+marker+"'"],check=True)
identity=subprocess.check_output(['psql','-X','-At','-v','ON_ERROR_STOP=1','-c',
                                  'SELECT system_identifier FROM pg_control_system()'],text=True).strip()
pathlib.Path(os.environ['W403_RESOURCE_MANIFEST']).write_text(json.dumps({
    'database':db,'pg_system_identifier':identity,'owner_marker':marker})+'\n')
PY
  export ATTACHMENT_REVIEW_CONFIG="$W403_CONFIG_PATH" ATTACHMENT_REVIEW_MANIFEST="$W403_RESOURCE_MANIFEST"
  # Keep per-test config reload on the same private file as BEAM -config.
  export IMBOY_TEST_CONFIG="$W403_CONFIG_PATH"
  export EUNIT_CONFIG="${W403_CONFIG_PATH%.config}" EUNIT_USE_RELAY=0 EUNIT_RELAY_TARGET=55432 EUNIT_OPTS=verbose
  export ERL_LIBS="$REPO/deps" IMBOY_HIRD_BIN="$REPO/deps/hird_runtime/target/release/hird"
  export HIRDPOC_PG_HOST=127.0.0.1 HIRDPOC_PG_PORT=55432 HIRDPOC_PG_USER=imboy_ci HIRDPOC_PG_DB="$PGDATABASE" HIRDPOC_PG_PASSWORD=''
  export TG16_PG_HOST=127.0.0.1 TG16_PG_PORT=55432 TG16_PG_USER=imboy_ci TG16_PG_DB="$PGDATABASE" TG16_PG_PASSWORD=''
  export TG19_EVIDENCE="$PRIVATE/textguard-$1" TEXTGUARD_T2S_TABLE_ID=test-t2s-v1
  export TEXTGUARD_CHECK_SECRET_FILE="$TG19_EVIDENCE/check.secret" TEXTGUARD_PUBLISH_SECRET_FILE="$TG19_EVIDENCE/publish.secret"
  export TG20_SCHEMA_FILE="$TG19_EVIDENCE/business-schema-subset.sql"
  export TG20_MIGRATION_UP="$REPO/priv/migrations/00000197_textguard_review_metadata.up.sql"
  export TG20_MIGRATION_DOWN="$REPO/priv/migrations/00000197_textguard_review_metadata.down.sql"
  python3 - "$REPO" <<'PY'
import importlib.util,json,os,pathlib,secrets,sys
repo=pathlib.Path(sys.argv[1]); out=pathlib.Path(os.environ['TG19_EVIDENCE']); out.mkdir(mode=0o700)
for name in ('TEXTGUARD_CHECK_SECRET_FILE','TEXTGUARD_PUBLISH_SECRET_FILE'):
 path=pathlib.Path(os.environ[name]); path.write_text(secrets.token_urlsafe(48)); path.chmod(0o600)
spec=importlib.util.spec_from_file_location('textguard_schema',repo/'test/acceptance/textguard/verify_textguard_business.py')
module=importlib.util.module_from_spec(spec); spec.loader.exec_module(module)
module.schema_subset(repo,out,lambda path,value:path.write_text(json.dumps(value)+'\n'))
PY
  export DIRECTORY_SYNC_INTTEST_PG_HOST=127.0.0.1 DIRECTORY_SYNC_INTTEST_PG_PORT=55432 DIRECTORY_SYNC_INTTEST_PG_USER=imboy_ci DIRECTORY_SYNC_INTTEST_PG_PASSWORD=fixture-local-trust
  export OA_CLOUD_MARKER_PORT=55432
  psql -X -At -v ON_ERROR_STOP=1 -c 'SELECT extname,extversion FROM pg_extension ORDER BY extname' > "$NATIVE_CI_ARTIFACTS/extensions-$1.txt"
  psql -X -At -v ON_ERROR_STOP=1 -c 'SELECT version FROM schema_migrations_history ORDER BY version' > "$NATIVE_CI_ARTIFACTS/migrations-$1.txt"
  local guards
  guards=$(psql -X -At -v ON_ERROR_STOP=1 -c "SELECT count(*) FROM pg_trigger WHERE NOT tgisinternal AND tgname='trg_00_c2c_order_guard' AND tgenabled IN('O','A') AND tgrelid IN('public.msg_store_staging'::regclass,'public.msg_c2c'::regclass,'public.msg_store'::regclass) AND tgfoid=to_regprocedure('public.fn_c2c_order_write_guard()')")
  [[ "$guards" == 3 ]] || { echo 'Fresh migration guard validation failed'; exit 1; }
}

root_command() {
  # Explicit list avoids inheriting runner access tokens or arbitrary test filters.
  local -a allowed=(W601_PROOF_QUEUE EB_TEST_PROOF_QUEUE EB_TEST_PROOF_NAMESPACE PATH LD_LIBRARY_PATH PG_CONFIG ERL_FLAGS ERL_LIBS PGHOST PGPORT PGUSER PGPASSWORD PGDATABASE EUNIT_CONFIG IMBOY_TEST_CONFIG IMBOY_EUNIT_MARKER_TEMPLATE EUNIT_USE_RELAY EUNIT_RELAY_TARGET EUNIT_OPTS W403_CONFIG_PATH W403_RESOURCE_MANIFEST ATTACHMENT_REVIEW_CONFIG ATTACHMENT_REVIEW_MANIFEST W202_GARAGE_ENDPOINT W202_GARAGE_BUCKET W202_GARAGE_REGION W202_GARAGE_ACCESS_KEY W202_GARAGE_SECRET_KEY IMBOY_GARAGE_ENDPOINT IMBOY_GARAGE_BUCKET IMBOY_GARAGE_PUBLIC_BUCKET IMBOY_GARAGE_PUBLIC_BASE_URL IMBOY_GARAGE_ACCESS_KEY IMBOY_GARAGE_SECRET_KEY IMBOY_ATTACHMENT_REGISTRY_FROM_GARAGE IMBOY_TEST_ENDPOINT IMBOY_TEST_ACCESS IMBOY_TEST_SECRET IMBOY_HIRD_BIN HIRDPOC_PG_HOST HIRDPOC_PG_PORT HIRDPOC_PG_USER HIRDPOC_PG_DB HIRDPOC_PG_PASSWORD DIRECTORY_SYNC_INTTEST_PG_HOST DIRECTORY_SYNC_INTTEST_PG_PORT DIRECTORY_SYNC_INTTEST_PG_USER DIRECTORY_SYNC_INTTEST_PG_PASSWORD OA_CLOUD_MARKER_PORT NATIVE_UID_XML TEXTGUARD_TEST_BINARY TG16_PG_HOST TG16_PG_PORT TG16_PG_USER TG16_PG_DB TG16_PG_PASSWORD TG19_EVIDENCE TEXTGUARD_T2S_TABLE_ID TEXTGUARD_CHECK_SECRET_FILE TEXTGUARD_PUBLISH_SECRET_FILE TG20_SCHEMA_FILE TG20_MIGRATION_UP TG20_MIGRATION_DOWN)
  ROOT_ENV=(sudo -n env -i "HOME=$HOME" USER=root LOGNAME=root "SUDO_UID=$(id -u)" "SUDO_GID=$(id -g)" LC_ALL=C.UTF-8 TMPDIR=/tmp)
  local name
  for name in "${allowed[@]}"; do [[ ! -v "$name" ]] || ROOT_ENV+=("$name=${!name}"); done
}

# UID isolation is an OS permission contract, not a W403 provider business test.
# Prove it directly with a real root-owned 0700 directory and a forked nobody UID.
sudo -n python3 scripts/ci/native-eunit-uid-preflight.py \
  "$PRIVATE" "$NATIVE_CI_ARTIFACTS/uid-proof.json"
sudo -n chown "$(id -u):$(id -g)" "$NATIVE_CI_ARTIFACTS/uid-proof.json"

# The full suite gets its own freshly migrated database. No module/test filter
# is passed to this command.
prepare_database full
# Candidate template binding for opted-in marker fixtures. Computed before root_command
# so only a well-formed "<system_identifier>:<digest12>" crosses the sudo env allowlist;
# an empty binding must never be exported (fixtures reject ""), so unset on fallback.
marker_template_binding="$(bash scripts/ci/ensure_marker_template.sh "${EUNIT_CONFIG%.config}" "$NATIVE_CI_ARTIFACTS/marker-template.log" make)"
if [[ "$marker_template_binding" =~ ^[0-9]+:[0-9a-f]{12}$ ]]; then
  export IMBOY_EUNIT_MARKER_TEMPLATE="$marker_template_binding"
  echo "candidate template binding: $marker_template_binding"
else
  unset IMBOY_EUNIT_MARKER_TEMPLATE
  echo 'candidate template unavailable; opted-in fixtures provision fresh'
fi
# The cluster was initialized by this runner and listens only on loopback.
psql -X -v ON_ERROR_STOP=1 -q <<'SQL'
CREATE ROLE imboy_eb_proof_worker LOGIN NOINHERIT;
GRANT eb_direct_proof_worker TO imboy_eb_proof_worker;
SQL
export W601_PROOF_QUEUE="$PRIVATE/widget-proof"
mkdir -m 700 "$W601_PROOF_QUEUE"
export EB_TEST_PROOF_QUEUE="$W601_PROOF_QUEUE" EB_TEST_PROOF_NAMESPACE=w403-garage
EB_PROOF_PG_HOST="$PGHOST" EB_PROOF_PG_PORT="$PGPORT" EB_PROOF_PG_DB="$PGDATABASE" \
EB_PROOF_PG_USER=imboy_eb_proof_worker EB_PROOF_PG_PASSWORD=fixture-local-trust EB_PROOF_PG_SSL=false \
EB_PROOF_STORAGE_NAMESPACE="$EB_TEST_PROOF_NAMESPACE" EB_PROOF_STORAGE_ENDPOINT="$W202_GARAGE_ENDPOINT" \
EB_PROOF_STORAGE_CONTAINER="$W202_GARAGE_BUCKET" EB_PROOF_STORAGE_ACCESS_KEY="$W202_GARAGE_ACCESS_KEY" \
EB_PROOF_STORAGE_SECRET_KEY="$W202_GARAGE_SECRET_KEY" IMBOY_WORKER_TMPDIR="$W601_PROOF_QUEUE" \
  bash scripts/ci/native-eunit-widget-proof.sh &
PROOF_PID=$!
root_command
printf 'FULL_COMMAND=IMBOYENV=local make eunit\n' | tee "$NATIVE_CI_ARTIFACTS/full-command.txt"
full_rc=0
python3 scripts/ci/native-eunit-capture.py "$PRIVATE/full.raw.log" "$NATIVE_CI_ARTIFACTS/full.log" \
  "${ROOT_ENV[@]}" bash -c 'IMBOYENV=local make eunit' || full_rc=$?
python3 scripts/ci/native-eunit-validate.py "$PRIVATE/full.raw.log" "$NATIVE_CI_ARTIFACTS/full-summary.json"
[[ "$full_rc" == 0 ]] || exit "$full_rc"
echo 'UNFILTERED_FULL_EUNIT_PASS'
