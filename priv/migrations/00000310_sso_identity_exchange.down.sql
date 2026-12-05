-- BE10 down: drop the SSO identity exchange tables.
-- Guard: refuse while unexpired unconsumed tickets exist (they are live
-- login credentials — rolling back with live tickets would strand holders).
DO $$
DECLARE
    live_tickets bigint;
BEGIN
    SELECT COUNT(*) INTO live_tickets
        FROM enterprise_sso_login_ticket
        WHERE consumed_at IS NULL AND expires_at > now();
    IF live_tickets > 0 THEN
        RAISE EXCEPTION
            'sso_live_tickets_present: % unconsumed ticket(s) exist; rollback refused',
            live_tickets
            USING ERRCODE = 'P0001';
    END IF;
END
$$;

DROP TABLE IF EXISTS enterprise_integration_sso_audience;
DROP TABLE IF EXISTS enterprise_sso_login_ticket;
DROP TABLE IF EXISTS enterprise_internal_assertion_nonce;
