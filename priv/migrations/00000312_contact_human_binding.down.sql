-- BE13 down: remove the visitor→human binding ledger. Guarded fail-closed
-- (BE07 309-down / BE11 311-down 先例): refuses while any non-deleted user
-- linkage rows exist — dropping would erase the only attribution of live
-- contact↔human associations.

DO $$
DECLARE
    live_rows bigint;
BEGIN
    SELECT COUNT(*) INTO live_rows
        FROM enterprise_contact_human_binding
        WHERE NOT binding_retired;
    IF live_rows > 0 THEN
        RAISE EXCEPTION
            'echb_live_binding_rows: % active enterprise_contact_human_binding row(s) exist; unbind or review before rollback',
            live_rows
            USING ERRCODE = 'P0001';
    END IF;
END
$$;

DROP TRIGGER IF EXISTS trg_echb_guard ON enterprise_contact_human_binding;
DROP FUNCTION IF EXISTS fn_echb_guard();
DROP INDEX IF EXISTS i_echb_org_user;
DROP INDEX IF EXISTS uq_echb_org_user_active;
DROP INDEX IF EXISTS uq_echb_org_contact_active;
DROP TABLE enterprise_contact_human_binding;
