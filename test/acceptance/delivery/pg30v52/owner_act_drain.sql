-- Synthetic PG18 only. Run via psql -X with retired_login and candidate_login.
-- This is a point-in-time prerequisite, never permission to enroll an act: key.
-- The operator must independently exclude old binaries from new credentials.
\set ON_ERROR_STOP on
BEGIN READ ONLY;
SELECT EXISTS (
    SELECT FROM pg_catalog.pg_roles old_login
    JOIN pg_catalog.pg_roles new_login ON new_login.oid <> old_login.oid
    WHERE old_login.rolname::text = :'retired_login'
      AND new_login.rolname::text = :'candidate_login'
      AND NOT old_login.rolcanlogin AND NOT old_login.rolsuper
      AND NOT old_login.rolcreaterole AND NOT old_login.rolbypassrls
      AND new_login.rolcanlogin AND NOT new_login.rolsuper
      AND NOT new_login.rolcreaterole AND NOT new_login.rolbypassrls
      AND pg_catalog.pg_has_role(new_login.oid,'v5_app_runtime','USAGE')
      AND NOT pg_catalog.pg_has_role(old_login.oid,'v5_app_runtime','MEMBER')
      AND NOT pg_catalog.pg_has_role(new_login.oid,'v5_fn_owner','MEMBER')
      AND NOT pg_catalog.pg_has_role(new_login.oid,'imboy_journal_decision_reader','MEMBER')
      AND NOT pg_catalog.pg_has_role(new_login.oid,'imboy_journal_decision_coordinator','MEMBER')
      AND NOT pg_catalog.pg_has_role(old_login.oid,new_login.oid,'MEMBER')
      AND NOT EXISTS (
          SELECT FROM pg_catalog.pg_roles r
          WHERE NOT r.rolsuper AND r.oid <> new_login.oid
            AND (r.rolcanlogin OR EXISTS (
                SELECT FROM pg_catalog.pg_stat_activity session_row
                WHERE session_row.usesysid=r.oid
            ))
            AND (pg_catalog.pg_has_role(r.oid,new_login.oid,'MEMBER')
              OR pg_catalog.pg_has_role(r.oid,'v5_app_runtime','MEMBER'))
      )
      AND NOT EXISTS (
          SELECT FROM pg_catalog.pg_stat_activity s WHERE s.usesysid=old_login.oid
      )
      AND NOT EXISTS (
          SELECT FROM pg_catalog.pg_prepared_xacts x WHERE x.database=current_database()
      )
      AND pg_catalog.pg_has_role(current_user,'pg_read_all_stats','USAGE')
      AND NOT pg_catalog.pg_is_in_recovery()
) AS drained
\gset
\if :drained
SELECT 'act_login_drained',current_database(),oid,rolname
FROM pg_catalog.pg_roles WHERE rolname::text=:'candidate_login';
\else
DO $$ BEGIN RAISE EXCEPTION 'act_drain_rejected'; END $$;
\endif
COMMIT;
