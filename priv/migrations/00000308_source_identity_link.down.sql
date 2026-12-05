-- BE05 down: drop the cross-source association record table.
-- Guard: refuse while any confirmed link exists (append-evidence discipline —
-- revoking all links first is the sanctioned path; a forced rollback with
-- live confirmations would destroy governance facts).

DO $$
DECLARE
    confirmed_rows bigint;
BEGIN
    SELECT COUNT(*) INTO confirmed_rows
        FROM enterprise_source_identity_link WHERE status = 'confirmed';
    IF confirmed_rows > 0 THEN
        RAISE EXCEPTION
            'esil_confirmed_links_present: % confirmed link(s) exist; rollback refused (revoke all links first)',
            confirmed_rows
            USING ERRCODE = 'P0001';
    END IF;
END
$$;

DROP INDEX IF EXISTS i_esil_org_status;
DROP TABLE enterprise_source_identity_link;
