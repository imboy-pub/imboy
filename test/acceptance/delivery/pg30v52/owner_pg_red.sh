#!/usr/bin/env bash
# P02 migration-314 baseline. 1 = reproduced unsafe commit, 2 = inconclusive.
# This witness schedules a handoff. It grants no rights and implements no fence.
set -euo pipefail
trap 'echo "PG_OWNER_INCONCLUSIVE" >&2; exit 2' ERR
cd "$(dirname "$0")/../../../.."
image=imboy/pg18:3.7.0-2
sql=$(python3 - <<'PY'
import re
from pathlib import Path

source = Path("src/repo/msg_journal_c2c_projector_callback.erl").read_text()
migration = Path("priv/migrations/00000314_msg_journal_projector_checkpoint.up.sql")
print("CREATE ROLE v5_fn_owner; CREATE ROLE v5_app_runtime;")
print(migration.read_text())
for name, args in (("ensure_checkpoint", "text,text"), ("lock_checkpoint", "text,text"),
                   ("update_checkpoint", "text,text,bigint")):
    block = source.split("\n" + name + "(Conn,", 1)[1].split("\n\n", 1)[0]
    body = block.split("<<", 1)[1].split(">>", 1)[0]
    if not re.fullmatch(r'\s*"[^"\\]+"(?:,\s*"[^"\\]+")*\s*', body):
        raise ValueError("Review changed SQL extraction for " + name)
    print(f"PREPARE {name}({args}) AS " + "".join(re.findall(r'"([^"]+)"', body)) + ";")
PY
)
# A foreground disposable container, no host mount, published port or external DSN.
result=$(docker run --rm -i --pull=never --network none --user postgres \
    --tmpfs /var/lib/postgresql:mode=1777 --entrypoint sh "$image" -ec '
    export PGDATA=/var/lib/postgresql/owner PGHOST=/tmp
    initdb --auth-local=trust --auth-host=reject --no-locale -E UTF8 >/dev/null
    pg_ctl -w -l /tmp/server.log -o "-c listen_addresses= -k /tmp" start >/dev/null
    # Replay the same PREPARE statements on a second connection for green.
    cat > /tmp/fixture.sql
    grep "^PREPARE " /tmp/fixture.sql > /tmp/green.sql
    sed -n "/^-- green start$/,/^-- green end$/p" /tmp/fixture.sql >> /tmp/green.sql
    exec psql -f /tmp/fixture.sql -X -qAt -U postgres -d postgres -v ON_ERROR_STOP=1
' <<SQL
$sql
SELECT version();
CREATE TEMP TABLE handoff_log (slot text, generation bigint, state text);
INSERT INTO handoff_log VALUES ('blue',41,'active');
SET ROLE v5_app_runtime;
SET application_name = 'blue-41';
BEGIN;
EXECUTE ensure_checkpoint('c','p');
EXECUTE lock_checkpoint('c','p');
EXECUTE update_checkpoint('c','p',1);
COMMIT;
BEGIN;
EXECUTE lock_checkpoint('c','p');
EXECUTE update_checkpoint('c','p',2);
ROLLBACK;
SELECT 'rollback_preserved=' || (1 / (last_partition_seq=1)::int) FROM public.msg_journal_projector_checkpoint;
RESET ROLE;
INSERT INTO handoff_log VALUES ('blue',41,'frozen'),('green',42,'active');
TABLE handoff_log;
\! psql -X -qAt -U postgres -d postgres -v ON_ERROR_STOP=1 -f /tmp/green.sql
\if false
-- green start
SET ROLE v5_app_runtime;
SET application_name = 'green-42';
BEGIN;
EXECUTE lock_checkpoint('c','p');
EXECUTE update_checkpoint('c','p',2);
COMMIT;
-- green end
\endif
SET ROLE v5_app_runtime;
SELECT 'green_committed=' || (2 / (last_partition_seq=2)::int) FROM public.msg_journal_projector_checkpoint;
SET application_name = 'blue-41';
BEGIN;
EXECUTE lock_checkpoint('c','p');
EXECUTE update_checkpoint('c','p',3);
COMMIT;
-- Independent session confirms committed state.
\connect postgres
SET ROLE v5_app_runtime;
SELECT 'after_stale=' || last_partition_seq FROM public.msg_journal_projector_checkpoint
 WHERE consumer_id='c' AND partition_key='p';
SQL
)
printf '%s\n' "$result"
if [[ "$result" == *$'\nafter_stale=3' ]]; then
    echo "RED: legacy writer blue-41 committed 2 -> 3 after green-42"
    exit 1
fi
echo "PG_OWNER_INCONCLUSIVE: require explicit fence rejection and unchanged state" >&2
exit 2
