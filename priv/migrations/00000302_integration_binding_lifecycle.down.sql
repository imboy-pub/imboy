SET lock_timeout = '5s';
SET statement_timeout = '15min';

LOCK TABLE enterprise_integration_binding_replay, enterprise_integration_org_binding
    IN ACCESS EXCLUSIVE MODE;

-- Roll back only before any revocation and after all replay windows drain.
-- Migration 299 cannot retain terminal binding state.
DO $$
BEGIN
    IF EXISTS (SELECT 1 FROM enterprise_integration_org_binding WHERE revoked_at IS NOT NULL) THEN
        RAISE EXCEPTION 'Rollback would erase terminal integration binding state';
    END IF;
    IF EXISTS (SELECT 1 FROM enterprise_integration_binding_replay WHERE expires_at > clock_timestamp()) THEN
        RAISE EXCEPTION 'Drain active integration binding replay windows before rollback';
    END IF;
END $$;

DROP TABLE enterprise_integration_binding_replay;
ALTER TABLE enterprise_integration_org_binding
    DROP CONSTRAINT ck_eiob_revoked_disabled,
    DROP COLUMN revoked_at,
    DROP COLUMN configuration_version;
