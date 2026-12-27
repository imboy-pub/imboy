"""Render a transactional, offline 398 upgrade. Never opens a DB connection."""
import hashlib
from pathlib import Path
import re
import sys

SOURCE = Path("priv/migrations/00000411_msg_journal_projector_owner.up.sql")
if not SOURCE.is_file():
    # Frozen 398 workflows still use the original source path.
    SOURCE = Path("priv/migrations/00000398_msg_journal_projector_owner.up.sql")
OLD = "d62bc02a7e6c6788e43a291815b87bebe6e86e84d02513daa5de3f038e99d92d"
RENEWAL = "c563ef8cceff25ae617bae086b6bddddd61e366e0bdb34ef34a4dec08d05f018"

NEW = "c0e73a44641f633f5e7566df973af408db3430f9292d49f4687b2edbc891b0c6"

def verified(data, expected):
    if hashlib.sha256(data).hexdigest() != expected:
        raise ValueError("unreviewed migration input")
    return data.decode("utf-8")


def fingerprints(source):
    bodies = re.findall(r"CREATE FUNCTION public\.(fn_msg_journal_\w+)\(.*? AS \$\$(.*?)\$\$;", source, re.S)
    return ",\n".join("('%s','%s')" % (name, hashlib.sha256(body.encode()).hexdigest())
                       for name, body in bodies)


def check(source):
    return f"""
DO $guard$
BEGIN
    IF EXISTS (
        WITH expected(name, digest) AS (VALUES {fingerprints(source)}),
        actual AS (
            SELECT proname::text AS name, encode(sha256(convert_to(prosrc,'UTF8')),'hex') AS digest
            FROM pg_proc WHERE pronamespace='public'::regnamespace
              AND proname IN (SELECT name FROM expected)
              AND proowner='v5_fn_owner'::regrole
        )
        SELECT * FROM expected EXCEPT SELECT * FROM actual
    ) THEN RAISE EXCEPTION 'owner398_function_drift'; END IF;
END
$guard$;
"""


def render(legacy):
    renewal = hashlib.sha256(legacy).hexdigest() == RENEWAL
    old = verified(legacy, RENEWAL if renewal else OLD)
    new = verified((Path(__file__).resolve().parents[3] / SOURCE).read_bytes(), NEW)
    # Reuse the audited function bodies and ACLs. Keep existing trigger OIDs.
    routines = new[new.index("CREATE FUNCTION public.fn_msg_journal_lease_live"):]
    routines = re.sub(r"CREATE (?:CONSTRAINT )?TRIGGER .*?;", "", routines, flags=re.S)
    routines = routines.replace("CREATE FUNCTION public.fn_msg_journal_owner_",
                                "CREATE OR REPLACE FUNCTION public.fn_msg_journal_owner_")
    if renewal:
        start = new.index("CREATE FUNCTION public.fn_msg_journal_reader_deadline")
        routines = new[start:new.index("CREATE FUNCTION public.fn_msg_journal_owner_transition", start)]
    column_guard = ("(SELECT count(*) FROM pg_attribute WHERE attrelid='public.msg_journal_projector_owner'::regclass "
                    "AND attname IN ('renewal_xid','prior_deadline') AND NOT attisdropped)")
    expected_columns = "2" if renewal else "0"
    return r"""\set ON_ERROR_STOP on
BEGIN;
SET LOCAL search_path=pg_catalog,pg_temp;
SET LOCAL lock_timeout='3s';
LOCK TABLE public.schema_migrations, public.msg_journal_projector_scope,
    public.msg_journal_projector_checkpoint, public.msg_journal_projector_owner,
    public.msg_journal_projector_decision IN ACCESS EXCLUSIVE MODE;
DO $guard$
BEGIN
    IF current_setting('track_commit_timestamp') <> 'on'
        OR to_regprocedure('public.fn_msg_journal_reader_deadline(text,text)') IS NOT NULL
        OR (SELECT count(*) FROM public.schema_migrations) <> 1
        OR NOT EXISTS (SELECT FROM public.schema_migrations WHERE version=398 AND dirty IS FALSE)
        OR EXISTS (SELECT FROM public.msg_journal_projector_owner WHERE phase <> 'FROZEN')
        OR EXISTS (
            SELECT FROM public.msg_journal_projector_owner o
            JOIN public.msg_journal_projector_checkpoint p USING (consumer_id,partition_key)
            JOIN public.msg_journal_projector_scope s USING (consumer_id,partition_key)
            LEFT JOIN public.msg_journal_projector_decision d USING (consumer_id,partition_key)
            GROUP BY o.consumer_id,o.partition_key,p.last_partition_seq
            HAVING count(d.through_seq) <> p.last_partition_seq
                OR coalesce(max(d.through_seq),0) <> p.last_partition_seq
                OR bool_or(d.epoch>o.epoch OR (d.deployment,d.tenant,d.lineage)
                            IS DISTINCT FROM (s.deployment,s.tenant,s.lineage)) FILTER (WHERE d.epoch IS NOT NULL))
        OR """ + column_guard + " <> " + expected_columns + """
        OR (SELECT count(*) FROM pg_trigger WHERE tgenabled='O' AND NOT tgisinternal AND
            (tgrelid,tgname) IN (
              ('public.msg_journal_projector_owner'::regclass,'trg_msg_journal_owner_commit'),
              ('public.msg_journal_projector_checkpoint'::regclass,'trg_msg_journal_owner_guard'),
              ('public.msg_journal_projector_scope'::regclass,'trg_msg_journal_scope_immutable'),
              ('public.msg_journal_projector_decision'::regclass,'trg_msg_journal_decision_immutable'))) <> 4
    THEN RAISE EXCEPTION 'owner398_upgrade_precondition'; END IF;
END
$guard$;
""" + check(old) + ("" if renewal else """
ALTER TABLE public.msg_journal_projector_owner
    ADD COLUMN renewal_xid xid8,
    ADD COLUMN prior_deadline timestamptz,
    ADD CHECK ((renewal_xid IS NULL) = (prior_deadline IS NULL)),
    ADD CHECK (prior_deadline IS NULL OR (phase='ACTIVE' AND prior_deadline<lease_until));
REVOKE SELECT (lease_until) ON public.msg_journal_projector_owner FROM imboy_journal_decision_reader;
""") + routines + check(new) + "\nCOMMIT;\n"


if __name__ == "__main__":
    sys.stdout.write(render(sys.stdin.buffer.read()))
