-- Typed WAL system group messages carry the authenticated integration source
-- and its non-member shadow as journal_from_id; no human identity is fabricated.
ALTER TABLE public.enterprise_message_origin
    DROP CONSTRAINT ck_emo_journal_origin,
    ADD CONSTRAINT ck_emo_journal_origin CHECK (
        (journal_projected AND journal_from_id IS NOT NULL AND journal_from_id > 0
            AND journal_to_id IS NOT NULL AND journal_to_id > 0
            AND ((conversation_kind = 'direct' AND journal_from_id <> journal_to_id)
                OR (conversation_kind IN ('group', 'channel') AND sender_kind = 'human' AND sender_user_id = journal_from_id)
                OR (conversation_kind = 'group' AND sender_kind = 'system'
                    AND origin_kind = 'integration_system'
                    AND application_id IS NULL AND integration_system_id IS NOT NULL
                    AND integration_system_id > 0 AND sender_user_id IS NULL)))
        OR (NOT journal_projected AND journal_from_id IS NULL AND journal_to_id IS NULL)
    );
