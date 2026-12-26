#!/usr/bin/env bash
# Disposable, network-isolated compatibility rehearsal only.
set -euo pipefail
umask 077
cd "$(dirname "$0")/../../../.."
migration=priv/migrations/00000398_msg_journal_projector_owner.up.sql
case ${1:-initial} in
  initial) revision=34bfb84821aa762e72bf2e227f878c2cd7712b91 ;;
  renewal) revision=b7ae601b8d38f8a398d7c7fd7b73597aa0168085 ;;
  *) exit 2 ;;
esac
render() {
  git show "$revision:$migration" | python3 -B scripts/ops/migration/upgrade_owner398.py
}
render >/dev/null
cid=$(docker run -d --rm --network none --pull=never --user postgres \
  --tmpfs /var/lib/postgresql:mode=1777 --entrypoint sh imboy/pg18:3.7.0-2 -ec '
    export PGDATA=/var/lib/postgresql/owner
    initdb --auth-local=trust --auth-host=reject --no-locale -E UTF8 >/dev/null
    exec postgres -c track_commit_timestamp=on -c listen_addresses= -k /tmp')
trap 'docker stop -t 5 "$cid" >/dev/null' EXIT
for _ in {1..40}; do
  if docker exec "$cid" pg_isready -h /tmp >/dev/null; then break; fi
  sleep 0.5
done
sql() { docker exec -i "$cid" psql -h /tmp -XqAt -v ON_ERROR_STOP=1; }
{
  echo 'CREATE ROLE v5_fn_owner; CREATE ROLE v5_app_runtime; CREATE ROLE imboy_journal_role_projector;'
  cat priv/migrations/00000314*up.sql
  echo
  git show "$revision:$migration"
  echo
} | sql
sql <<'SQL'
CREATE TABLE public.schema_migrations(version bigint PRIMARY KEY, dirty boolean NOT NULL);
INSERT INTO public.schema_migrations VALUES (398,false);
INSERT INTO public.msg_journal_projector_scope VALUES ('legacy','p','lab','t','line1');
SELECT public.fn_msg_journal_owner_transition('legacy','p','reserve','blue',0,'a',0,repeat('A',32));
SELECT public.fn_msg_journal_owner_transition('legacy','p','activate','blue',1,'a',60000,repeat('A',32));
BEGIN;
SELECT public.fn_msg_journal_owner_admit('legacy','p','blue',1,'a',0,1,repeat('A',32),'one','lab','t','line1');
UPDATE public.msg_journal_projector_checkpoint SET last_partition_seq=1 WHERE consumer_id='legacy';
COMMIT;
SQL
reject() {
  local result
  if result=$(render | sql 2>&1); then exit 1; fi
  [[ $result == *owner398_upgrade_precondition* ]]
}
reject
sql <<<"SELECT public.fn_msg_journal_owner_transition('legacy','p','freeze','blue',1,'a',0,repeat('A',32))"
history() {
  sql <<<"SELECT o.epoch,o.instance_id,o.handoff_id,o.phase,last_partition_seq,through_seq,event_id,decision_id,commit_xid
          FROM public.msg_journal_projector_owner o JOIN public.msg_journal_projector_checkpoint USING(consumer_id,partition_key)
          JOIN public.msg_journal_projector_decision d USING(consumer_id,partition_key) WHERE consumer_id='legacy'"
}
before=$(history)
[[ $before == '1|blue|a|FROZEN|1|1|one|'* ]]
sql <<<"UPDATE public.schema_migrations SET dirty=true"
reject
sql <<<"UPDATE public.schema_migrations SET dirty=false"
sql <<<"ALTER TABLE public.msg_journal_projector_owner DISABLE TRIGGER trg_msg_journal_owner_commit"
reject
sql <<<"ALTER TABLE public.msg_journal_projector_owner ENABLE TRIGGER trg_msg_journal_owner_commit"
render | sql
reject
[[ $(history) == "$before" ]]
sql <<'SQL'
SELECT public.fn_msg_journal_owner_transition('legacy','p','reserve','green',1,'b',0,repeat('B',32));
SELECT public.fn_msg_journal_owner_transition('legacy','p','activate','green',2,'b',60000,repeat('B',32));
SELECT public.fn_msg_journal_owner_transition('legacy','p','renew','green',2,'b',90000,repeat('B',32));
BEGIN;
SELECT public.fn_msg_journal_owner_admit('legacy','p','green',2,'b',1,2,repeat('B',32),'two','lab','t','line1');
UPDATE public.msg_journal_projector_checkpoint SET last_partition_seq=2 WHERE consumer_id='legacy';
COMMIT;
SQL
[[ $(sql <<<"SELECT count(*) FROM public.msg_journal_projector_decision WHERE consumer_id='legacy'") == 2 ]]
[[ $(sql <<'SQL'
SET ROLE imboy_journal_decision_reader;
SELECT public.fn_msg_journal_reader_deadline('legacy','p') > extract(epoch from clock_timestamp())*1000
  AND NOT has_column_privilege(current_user,'public.msg_journal_projector_owner','lease_until','SELECT')
  AND NOT has_function_privilege('v5_app_runtime','public.fn_msg_journal_reader_deadline(text,text)','EXECUTE');
SQL
) == t ]]
echo OWNER398_UPGRADE_OK
