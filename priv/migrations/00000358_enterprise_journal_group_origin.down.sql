-- Refuse to discard the provenance of a committed enterprise group message.
LOCK TABLE public.enterprise_message_origin IN ACCESS EXCLUSIVE MODE;
DO $$
BEGIN
    IF EXISTS (SELECT 1 FROM public.enterprise_message_origin WHERE journal_projected AND conversation_kind = 'group') THEN
        RAISE EXCEPTION 'Cannot downgrade enterprise group origin with Journal projection history'
            USING ERRCODE='55000';
    END IF;
END
$$;

ALTER TABLE public.enterprise_message_origin
    DROP CONSTRAINT ck_emo_journal_origin,
    ADD CONSTRAINT ck_emo_journal_direct CHECK (
        (journal_projected AND conversation_kind = 'direct'
            AND journal_from_id IS NOT NULL AND journal_from_id > 0
            AND journal_to_id IS NOT NULL AND journal_to_id > 0 AND journal_from_id <> journal_to_id)
        OR (NOT journal_projected AND journal_from_id IS NULL AND journal_to_id IS NULL)
    );
