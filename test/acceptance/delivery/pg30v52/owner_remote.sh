#!/usr/bin/env bash
# Disposable loopback mTLS + fresh single-member Ra. No production config or keys.
set -euo pipefail
umask 077
cd "$(dirname "$0")/../../../.."
base=$PWD
journal=$(cd "${1:?local Journal checkout required}" && pwd)
unset FIXTURE_BLUE FIXTURE_GREEN
image=imboy/pg18:3.7.0-2
paths=("$base"/deps/*/ebin "$base"/ebin "$journal"/_build/test/lib/*/ebin)
entry=run
if [[ $# == 2 && $2 == --receipt-quorum ]]; then
  entry=receipt_quorum
  set -- "$1"
fi
if [[ ${!#} == --lease-apply ]]; then
  entry=run_expiry
  set -- "${@:1:$#-1}"
fi
unset PG30_TEST_SIGNED_DEADLINE
if [[ ${!#} == --signed-deadline ]]; then
  export PG30_TEST_SIGNED_DEADLINE=1
  set -- "${@:1:$#-1}"
fi
if [[ $# == 4 ]]; then
  [[ $4 =~ ^sha256:[0-9a-f]{64}$ ]]
  image=$4
  FIXTURE_BLUE=$(cd "$2" && pwd)
  FIXTURE_GREEN=$(cd "$3" && pwd)
  export FIXTURE_BLUE FIXTURE_GREEN
  paths=("$FIXTURE_BLUE"/*/ebin)
  python3 -B - "$FIXTURE_BLUE" "$FIXTURE_GREEN" <<'PYBEAM'
from pathlib import Path
import sys
def client(root):
    path, = Path(root).glob("imboy-*/ebin/msg_journal_transport_client.beam")
    return path.read_bytes()
if client(sys.argv[1]) == client(sys.argv[2]):
    raise SystemExit("identical transport clients")
PYBEAM
elif [[ $# != 1 ]]; then exit 2; fi
work=$(mktemp -d)
cid=
cleanup() {
  if [[ -n "$cid" ]]; then docker stop -t 5 "$cid" >/dev/null; fi
  python3 -c "import shutil,sys; shutil.rmtree(sys.argv[1])" "$work"
}
trap cleanup EXIT
cd "$work"
openssl req -x509 -newkey rsa:2048 -nodes -days 1 -subj /CN=fixture-root \
  -keyout ca.key -out ca.pem 2>/dev/null
for n in client server; do
  openssl req -newkey rsa:2048 -nodes -subj "/CN=$n" -keyout "$n.key" -out "$n.csr" 2>/dev/null
  printf 'subjectAltName=DNS:localhost\nextendedKeyUsage=%sAuth\n' "$n" > "$n.ext"
  openssl x509 -req -in "$n.csr" -CA ca.pem -CAkey ca.key -CAcreateserial \
    -extfile "$n.ext" -days 1 -out "$n.pem" 2>/dev/null
done
openssl x509 -in client.pem -outform DER -out client.der
POSTGRES_PASSWORD=$(openssl rand -hex 24)
export POSTGRES_PASSWORD IMBOYENV=test
cid=$(docker run --rm --pull=never -d -e POSTGRES_PASSWORD -e POSTGRES_USER=pg30_bootstrap -e POSTGRES_DB=imboy_pg30_isolated -p 127.0.0.1::5432 "$image" \
  postgres -c track_commit_timestamp=on -c "listen_addresses=*" -c timescaledb.telemetry_level=off -c shared_preload_libraries=pg_jieba,timescaledb,pg_stat_statements)
endpoint=$(docker port "$cid" 5432/tcp)
[[ $endpoint =~ ^127\.0\.0\.1:([0-9]+)$ ]]
export FIXTURE_PORT="${BASH_REMATCH[1]}"
for _ in {1..60}; do
  if docker exec "$cid" pg_isready -h 127.0.0.1 -U pg30_bootstrap >/dev/null; then break; fi
  sleep 1
done
docker exec -i "$cid" psql -Xq -v ON_ERROR_STOP=1 -U pg30_bootstrap -d postgres <<SQL
CREATE ROLE imboy LOGIN SUPERUSER PASSWORD '$POSTGRES_PASSWORD';
SELECT 'CREATE DATABASE imboy_pg30_isolated' WHERE NOT EXISTS (SELECT FROM pg_database WHERE datname='imboy_pg30_isolated') \gexec
ALTER DATABASE imboy_pg30_isolated OWNER TO imboy;
SQL
export PGDATABASE=imboy_pg30_isolated
export PYTHONPATH="$base/scripts/ci/pg30-v53"
sql() { docker exec -i "$cid" psql -XqAt -v ON_ERROR_STOP=1 -U pg30_bootstrap -d "$PGDATABASE"; }
python3 -B - "$base" <<'PYEXT' | sql
import sys
from pathlib import Path
from prepare_v53 import extensions
for name in extensions(Path(sys.argv[1])):
    print(f'CREATE EXTENSION IF NOT EXISTS "{name}";')
PYEXT
PGHOST=127.0.0.1 PGPORT="$FIXTURE_PORT" PGUSER=imboy PGPASSWORD="$POSTGRES_PASSWORD" \
  IMBOY_DIR="$base" escript "$base/scripts/ops/migration/drill_migrate.escript" up >migration.log 2>&1 || {
  echo 'fixture migration failed' >&2
  exit 1
}
[[ $(sql <<<"SELECT version || '|' || dirty FROM public.schema_migrations") == '411|false' ]]
sql <<'SQL'
ALTER ROLE imboy NOSUPERUSER;
GRANT v5_app_runtime TO imboy;
INSERT INTO public.msg_journal_c2c_cutover(partition_key,cutover_epoch,journal_start_seq,conv_start_seq,
  legacy_high_water_seq,state,activated_at) VALUES ('c2c:1:2',1,1,1,0,'active',clock_timestamp()), ('c2c:3:4',1,1,1,0,'active',clock_timestamp());
INSERT INTO public.msg_journal_projector_scope VALUES ('postgres-projector-v1','c2c:1:2','lab','t','line1');
INSERT INTO public.msg_journal_projector_scope VALUES ('postgres-projector-v1','c2c:3:4','lab','t','line1');
INSERT INTO public.msg_journal_projector_scope VALUES ('postgres-projector-v1','c2cmut:2:1','lab','t','line1');
INSERT INTO public."user"(id,password,account,account_type,status,reg_ip,reg_cosv)
  VALUES (90001,'x','ownfixture1',0,1,'127.0.0.1','x'), (90002,'x','ownfixture2',0,1,'127.0.0.1','x');
INSERT INTO public.organization(id,name,owner_id,status,branding,settings,created_at,updated_at)
  VALUES (90003,'owner-fixture',90001,'active','{}','{}',now(),now());
INSERT INTO public.enterprise_application(id,organization_id,principal_user_id,application_key,name)
  VALUES (90004,90003,90002,'owner-fixture','owner fixture');
INSERT INTO public.bot(user_id,name,username,owner_uid,webhook_url,events,is_public,status,created_at,updated_at)
  VALUES (90002,'fixture','eapp_owner_fixture',90002,'http://127.0.0.1:1/fixture',
          '["message.enterprise.read"]',false,1,now(),now());
-- A nontransactional counter proves the rejected INSERT was actually reached.
CREATE SEQUENCE public.fixture_outbox_attempt;
CREATE FUNCTION public.fixture_fail_first() RETURNS trigger LANGUAGE plpgsql SECURITY DEFINER
SET search_path=pg_catalog AS $$
BEGIN
  IF nextval('public.fixture_outbox_attempt')=1 THEN
    RAISE EXCEPTION 'fixture_outbox_failure';
  END IF;
  RETURN NEW;
END $$;
CREATE TRIGGER fixture_first AFTER INSERT ON public.bot_delivery
FOR EACH ROW WHEN (NEW.event_type='message.enterprise.read') EXECUTE FUNCTION public.fixture_fail_first();
CREATE TABLE fixture_audit(seq bigint PRIMARY KEY, writer integer, actor text, epoch bigint);
CREATE FUNCTION fixture_audit_writer() RETURNS trigger LANGUAGE plpgsql SECURITY DEFINER
SET search_path=pg_catalog AS $$
BEGIN
  INSERT INTO public.fixture_audit VALUES (NEW.through_seq,pg_backend_pid(),NEW.instance_id,NEW.epoch);
  RETURN NEW;
END $$;
CREATE TRIGGER fixture_writer AFTER INSERT ON public.msg_journal_projector_decision
FOR EACH ROW WHEN (NEW.partition_key='c2c:1:2') EXECUTE FUNCTION fixture_audit_writer();
SQL

if [[ $entry == receipt_quorum ]]; then
  erlc -Werror "$base/src/msg_journal_decision_relay.erl" "$base/test/acceptance/delivery/pg30v52/receipt_quorum.erl"
  erl +S 2:2 -noshell -no_dot_erlang -name "receipt_$$@127.0.0.1" -kernel inet_dist_use_interface '{127,0,0,1}' \
    -pa "$base"/deps/epgsql/ebin "$journal"/_build/default/lib/*/ebin "$work" \
    -eval 'try receipt_quorum:run() of ok -> halt(0) catch _:R:St ->
        [{M,F,_,Info}|_] = St, io:format("failure ~p ~p:~p line ~p~n",[is_atom(R) andalso R,M,F,proplists:get_value(line,Info)]),halt(2) end.' \
    >fixture.log 2>&1 || { grep -E '^(receipt_stage=|failure )' fixture.log; exit 2; }
  grep -Fx RECEIPT_QUORUM_OK fixture.log
  exit 0
fi

python3 -B -c 'import dualslot_x64 as d; d._install_checkpoint_audit(print)' |
  sql
FIXTURE_WRITER=$(openssl rand -hex 24)
FIXTURE_READER=$(openssl rand -hex 24)
export FIXTURE_WRITER FIXTURE_READER
sql <<SQL
CREATE ROLE pg30_owner_writer LOGIN NOINHERIT PASSWORD '$FIXTURE_WRITER';
CREATE ROLE pg30_owner_reader LOGIN NOINHERIT PASSWORD '$FIXTURE_READER';
GRANT imboy_journal_decision_coordinator TO pg30_owner_writer;
GRANT imboy_journal_decision_reader TO pg30_owner_reader;
SQL
erlc -Werror "$base/test/acceptance/delivery/pg30v52/pg30_slot_authority.erl" "$base/test/acceptance/delivery/pg30v52/owner_remote.erl"
# OTP exceptions can include capability-bearing call arguments. Keep raw output private.
if ! erl -noshell -no_dot_erlang -pa "${paths[@]}" \
    -s owner_remote "$entry" -s init stop >fixture.log 2>&1; then
  grep -E '^owner_stage=(setup|slots|outbox|generation_[1-5]|freeze)$' fixture.log >&2 || true
  echo "remote owner rehearsal failed" >&2
  exit 2
fi
if [[ $entry == run_expiry ]]; then
  grep -Fx 'lease_stage=relay_refused_expired' fixture.log || exit 2
  if grep -Fx 'lease_stage=expired_checkpoint_advanced' fixture.log; then exit 1; fi
  grep -Fx 'lease_stage=journal_refused_expired' fixture.log || exit 2
  exit 0
fi
python3 -B - "$cid" <<'PY'
import hashlib
import subprocess
import sys
import dualslot_x64 as d


def query(sql):
    return subprocess.check_output(
        ["docker", "exec", "-i", sys.argv[1], "psql", "-XqAt", "-v", "ON_ERROR_STOP=1", "-U", "pg30_bootstrap", "-d", "imboy_pg30_isolated"],
        input=sql, text=True)


def digest(value):
    return hashlib.sha256(value.encode()).hexdigest()


rows = d._writer_receipts(query, "c2c:1:2", 0, d._checkpoint_max_seq(query))
actors = query("SELECT actor FROM fixture_audit ORDER BY seq").splitlines()
expected = [(digest(actor), n, digest(tag)) for n, (actor, tag) in enumerate(zip(
    actors, ["one", "two", "three", "four", "five"]), 1)]
if list(rows.values()) != expected:
    raise SystemExit("transaction receipt mismatch")
d._drop_checkpoint_audit(query)
print("REMOTE_SIGNED_HANDOFF_OK")
PY
