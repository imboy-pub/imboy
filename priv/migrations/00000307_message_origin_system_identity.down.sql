-- BE08 down: revert system-origin columns on enterprise_message_origin.
--
-- Guard (frozen in be08-be11-runtime-freeze.md §A-2): rollback is only legal
-- while NO integration-system origin row exists. System-origin rows are
-- append-only evidence (migration 00000140 discipline) — a rollback with
-- live system rows would destroy audit facts, so it is refused here.

DO $$
DECLARE
    system_rows bigint;
BEGIN
    SELECT COUNT(*) INTO system_rows
        FROM enterprise_message_origin
        WHERE origin_kind = 'integration_system'
           OR integration_system_id IS NOT NULL;
    IF system_rows > 0 THEN
        RAISE EXCEPTION
            'emo_system_origin_rows_present: % integration_system origin row(s) exist; rollback refused (append-only evidence)',
            system_rows
            USING ERRCODE = 'P0001';
    END IF;
END
$$;

ALTER TABLE enterprise_message_origin
    DROP CONSTRAINT ck_emo_sender_kind;

ALTER TABLE enterprise_message_origin
    ADD CONSTRAINT ck_emo_sender_kind
        CHECK (sender_kind = ANY (ARRAY['application'::text, 'human'::text]));

ALTER TABLE enterprise_message_origin
    DROP CONSTRAINT ck_emo_system_no_uid,
    DROP CONSTRAINT ck_emo_origin_identity,
    DROP CONSTRAINT fk_emo_integration_system,
    DROP CONSTRAINT ck_emo_origin_kind;

ALTER TABLE enterprise_message_origin
    ALTER COLUMN application_id SET NOT NULL,
    DROP COLUMN integration_system_id,
    DROP COLUMN origin_kind;
