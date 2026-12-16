SET lock_timeout = '5s';
SET statement_timeout = '15min';

-- 对称回滚（00000391）：先拒绝孤儿系统票据（守卫），再逐项还原
-- 00000181 冻结形态。

DO $$
BEGIN
    IF EXISTS (
        SELECT 1 FROM enterprise_oa_login_ticket WHERE integration_system_id IS NOT NULL
    ) THEN
        RAISE EXCEPTION 'orphan integration-system oa login tickets; purge rows before downgrade';
    END IF;
END $$;

ALTER TABLE enterprise_oa_login_ticket
    DROP CONSTRAINT ck_eolt_credential_fk,
    ALTER COLUMN credential_id SET NOT NULL,
    ALTER COLUMN application_id SET NOT NULL,
    DROP CONSTRAINT fk_eolt_organization,
    DROP COLUMN organization_id,
    DROP CONSTRAINT fk_eolt_integration_key,
    DROP COLUMN integration_key_id,
    DROP CONSTRAINT fk_eolt_src_system,
    DROP CONSTRAINT ck_eolt_source_fk,
    DROP COLUMN source_kind,
    DROP COLUMN source_id,
    DROP COLUMN integration_system_id;
