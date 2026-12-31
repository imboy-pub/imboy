-- DBA only. Supply public pins from the independently approved cluster inventory.
-- Never learn pins from replies. A conflict requires a separate rotation procedure.
\set ON_ERROR_STOP on
BEGIN;
CREATE TEMP TABLE target_root ON COMMIT DROP AS
SELECT :'consumer'::text AS consumer_id, :'partition'::text AS partition_key,
       :'deployment'::text AS deployment, :'tenant'::text AS tenant, :'lineage'::text AS lineage,
       decode(:'authority','hex') AS authority,decode(:'member_a','hex') AS a,
       decode(:'member_b','hex') AS b,decode(:'member_c','hex') AS c;
DO $$
BEGIN
 IF NOT EXISTS (SELECT FROM pg_temp.target_root t JOIN public.msg_journal_projector_scope
      USING(consumer_id,partition_key,deployment,tenant,lineage)
      WHERE t.authority NOT IN (t.a,t.b,t.c)) THEN RAISE EXCEPTION 'invalid_witness_scope'; END IF;
 INSERT INTO public.msg_journal_witness_root
 SELECT consumer_id,partition_key,authority,a,b,c FROM pg_temp.target_root;
END $$;
COMMIT;
