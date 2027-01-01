-- Restore the exact migration 359 predicate. The single ALTER is atomic: if
-- accepted typed system group rows exist, validation refuses the downgrade.
-- No rows are deleted/rewritten, and the migration runner retains its dirty
-- marker for operator recovery instead of falsely recording compatibility.
ALTER TABLE public.enterprise_message_origin
    DROP CONSTRAINT ck_emo_journal_origin,
    ADD CONSTRAINT ck_emo_journal_origin CHECK (
        (journal_projected AND journal_from_id IS NOT NULL AND journal_from_id > 0
            AND journal_to_id IS NOT NULL AND journal_to_id > 0
            AND ((conversation_kind = 'direct' AND journal_from_id <> journal_to_id)
                OR (conversation_kind IN ('group', 'channel') AND sender_kind = 'human' AND sender_user_id = journal_from_id)))
        OR (NOT journal_projected AND journal_from_id IS NULL AND journal_to_id IS NULL)
    );
