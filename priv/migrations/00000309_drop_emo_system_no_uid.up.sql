-- BE07 down-stream fix (A0 ruling SD-02, 2026-12-04): drop the redundant
-- ck_emo_system_no_uid constraint from migration 00000307.
--
-- Invariant matrix (why this is safe):
--   * "system origin rows carry no human uid" is fully enforced by
--     00000140 ck_emo_human_sender:
--         (sender_kind = 'human') = (sender_user_id IS NOT NULL)
--     — any row with sender_kind <> 'human' (incl. 'system') is forced to
--     sender_user_id IS NULL by the backward arm.
--   * ck_emo_system_no_uid re-stated that invariant on the origin_kind axis
--     (origin_kind = 'integration_system' ⇒ sender_user_id IS NULL) under
--     the BE08-era assumption that integration-system origin rows are
--     system-sender only. BE07 (human delegation via ibs_ sources) breaks
--     that assumption: delegated-human rows are legitimately
--     origin_kind='integration_system' + sender_kind='human' +
--     sender_user_id=<resolved human uid> (ck_emo_human_sender forward arm
--     forces the uid to be present).
--   * Net effect of dropping: zero invariant lost; BE07 delegated-human
--     origin rows become writable.

DO $$
DECLARE
    bad_rows bigint;
BEGIN
    -- Defensive guard (theoretically empty set): only rows that would be
    -- illegal under every historical schema must block the drop.
    SELECT COUNT(*) INTO bad_rows
        FROM enterprise_message_origin
        WHERE origin_kind = 'integration_system'
          AND sender_user_id IS NOT NULL
          AND sender_kind <> 'human';
    IF bad_rows > 0 THEN
        RAISE EXCEPTION
            'emo_system_origin_nonhuman_uid_rows: % row(s) with integration_system origin, non-human sender_kind and non-NULL uid exist; data integrity review required before drop',
            bad_rows
            USING ERRCODE = 'P0001';
    END IF;
END
$$;

ALTER TABLE enterprise_message_origin
    DROP CONSTRAINT ck_emo_system_no_uid;
