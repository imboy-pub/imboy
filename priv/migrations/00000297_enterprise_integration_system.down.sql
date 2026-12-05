-- Roll back 00000297. Refuse to destroy existing integration systems
-- (they own access keys and — after BE02/00000299 — org bindings); restoring
-- requires a compatible backup instead of silent data loss.
-- Note: down migrations run in reverse order, so 00000298.down (access key
-- table) has already completed when this file runs; this guard only inspects
-- the system table itself.
-- erlang_migrate supplies the transaction; do not add BEGIN/COMMIT here.
SET lock_timeout = '5s';
SET statement_timeout = '15min';

LOCK TABLE enterprise_integration_system IN ACCESS EXCLUSIVE MODE;

DO $$
BEGIN
    IF EXISTS (SELECT 1 FROM enterprise_integration_system) THEN
        RAISE EXCEPTION 'cannot roll back 297 while integration systems exist; restore a compatible backup instead'
            USING ERRCODE = '23514';
    END IF;
END $$;

DROP INDEX i_eis_status;
DROP TABLE enterprise_integration_system;
