-- Roll back 00000298. Refuse while any access key row exists (keys are the
-- credential chain for live integrations); a compatible backup must be
-- restored instead of silently destroying credentials.
-- erlang_migrate supplies the transaction; do not add BEGIN/COMMIT here.
SET lock_timeout = '5s';
SET statement_timeout = '15min';

LOCK TABLE enterprise_integration_access_key IN ACCESS EXCLUSIVE MODE;

DO $$
BEGIN
    IF EXISTS (SELECT 1 FROM enterprise_integration_access_key) THEN
        RAISE EXCEPTION 'cannot roll back 298 while integration access keys exist; restore a compatible backup instead'
            USING ERRCODE = '23514';
    END IF;
END $$;

DROP INDEX i_eiak_system;
DROP TABLE enterprise_integration_access_key;
