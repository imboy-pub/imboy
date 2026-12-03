-- BE07 down (SD-02): restore ck_emo_system_no_uid per migration 00000307
-- original definition (verbatim from 00000307 up lines 43-44). Re-adding the
-- CHECK validates existing rows — any committed integration_system origin
-- row carrying a non-NULL sender_user_id will fail the ALTER (23514), which
-- is the correct fail-closed behaviour for a rollback that would otherwise
-- make committed delegated-human rows illegal under the restored two-invariant
-- regime.
ALTER TABLE enterprise_message_origin
    ADD CONSTRAINT ck_emo_system_no_uid CHECK (
        origin_kind <> 'integration_system' OR sender_user_id IS NULL);
