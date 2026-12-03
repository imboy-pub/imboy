-- BE11 down: guarded rollback (BE07 m02 / BE08 307-down 先例 — fail-closed
-- against orphaned system-side state). Refuses while any system-owned
-- delivery row exists: dropping the owner column would erase the only
-- attribution of those ledger rows. Archived configuration rows alone do not
-- block the drop (they carry no delivery debt), but by then the config table
-- itself only exists to serve the system leg — an empty live set means the
-- feature was never exercised.

DO $$
DECLARE
    bad_deliveries bigint;
    bad_configs bigint;
BEGIN
    SELECT COUNT(*) INTO bad_deliveries
        FROM bot_delivery
        WHERE ewh_owner_integration_system_id IS NOT NULL;
    SELECT COUNT(*) INTO bad_configs
        FROM enterprise_webhook_config
        WHERE deleted_at IS NULL;
    IF bad_deliveries > 0 THEN
        RAISE EXCEPTION
            'bwd_system_owner_rows: % system-owned bot_delivery row(s) exist; data integrity review required before rollback',
            bad_deliveries
            USING ERRCODE = 'P0001';
    END IF;
    IF bad_configs > 0 THEN
        RAISE EXCEPTION
            'ewc_live_config_rows: % live enterprise_webhook_config row(s) exist; disable and soft-delete subscriptions before rollback',
            bad_configs
            USING ERRCODE = 'P0001';
    END IF;
END
$$;

DROP INDEX IF EXISTS i_bwd_owner_system;
ALTER TABLE bot_delivery DROP CONSTRAINT ck_bwd_owner_org_anchor;
ALTER TABLE bot_delivery DROP CONSTRAINT ck_bwd_owner_owned;
ALTER TABLE bot_delivery DROP CONSTRAINT ck_bwd_owner_exclusive;
ALTER TABLE bot_delivery DROP COLUMN ewh_owner_integration_system_id;

-- 恢复 141 原式 owner pair（守卫已确认无 system 行——恢复后旧语义对全部
-- 存量行成立）。
ALTER TABLE bot_delivery
    ADD CONSTRAINT ck_ewh_delivery_owner_pair
        CHECK ((ewh_owner_organization_id IS NULL)
               = (ewh_owner_application_id IS NULL));

DROP TABLE enterprise_webhook_config;
