#!/usr/bin/env bash
# Disposable loopback mTLS + fresh single-member Ra. No production config or keys.
set -euo pipefail
umask 077
cd "$(dirname "$0")/../../../.."
base=$PWD
journal=$(cd "${1:?local Journal checkout required}" && pwd)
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
POSTGRES_PASSWORD=$(openssl rand -hex 32)
export POSTGRES_PASSWORD
cid=$(docker run --rm --pull=never -d -e POSTGRES_PASSWORD -p 127.0.0.1::5432 imboy/pg18:3.7.0-2)
endpoint=$(docker port "$cid" 5432/tcp)
[[ $endpoint =~ ^127\.0\.0\.1:([0-9]+)$ ]]
export FIXTURE_PORT="${BASH_REMATCH[1]}"
for _ in {1..60}; do
  if docker exec "$cid" pg_isready -h 127.0.0.1 -U postgres >/dev/null; then break; fi
  sleep 1
done
{
  echo 'CREATE ROLE v5_fn_owner; CREATE ROLE v5_app_runtime; CREATE ROLE imboy_journal_role_projector;'
  cat "$base"/priv/migrations/00000314*.up.sql "$base"/priv/migrations/00000398*.up.sql
  echo
  cat <<'SQL'
INSERT INTO public.msg_journal_projector_scope VALUES ('postgres-projector-v1','c2c:1:2','lab','t','line1');
CREATE TABLE fixture_audit(seq bigint PRIMARY KEY, writer integer, actor text, epoch bigint);
CREATE FUNCTION fixture_audit_writer() RETURNS trigger LANGUAGE plpgsql SECURITY DEFINER
SET search_path=pg_catalog AS $$
BEGIN
  INSERT INTO public.fixture_audit VALUES (NEW.through_seq,pg_backend_pid(),NEW.instance_id,NEW.epoch);
  RETURN NEW;
END $$;
CREATE TRIGGER fixture_writer AFTER INSERT ON public.msg_journal_projector_decision
FOR EACH ROW EXECUTE FUNCTION fixture_audit_writer();
SQL
} | docker exec -i "$cid" psql -Xq -v ON_ERROR_STOP=1 -U postgres
export PYTHONPATH="$base/scripts/ci/pg30-v53"
python3 -B -c 'import dualslot_x64 as d; d._install_checkpoint_audit(print)' |
  docker exec -i "$cid" psql -Xq -v ON_ERROR_STOP=1 -U postgres
erlc -Werror "$base/test/acceptance/delivery/pg30v52/owner_remote.erl"
# OTP exceptions can include capability-bearing call arguments. Keep raw output private.
if ! erl -noshell -no_dot_erlang -pa "$base"/deps/epgsql/ebin "$base"/ebin "$journal"/_build/test/lib/*/ebin \
    -s owner_remote run -s init stop >fixture.log 2>&1; then
  grep -E '^owner_stage=(setup|slots|generation_[1-5]|freeze)$' fixture.log >&2 || true
  echo "remote owner rehearsal failed" >&2
  exit 1
fi
python3 -B - "$cid" <<'PY'
import hashlib
import subprocess
import sys
import dualslot_x64 as d


def query(sql):
    return subprocess.check_output(
        ["docker", "exec", "-i", sys.argv[1], "psql", "-XqAt", "-v", "ON_ERROR_STOP=1", "-U", "postgres"],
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
