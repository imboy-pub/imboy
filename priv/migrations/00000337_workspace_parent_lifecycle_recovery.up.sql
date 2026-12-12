ALTER TABLE public.msg_journal_c2g_parent_authority_intent
    ADD COLUMN reserved_at timestamptz NOT NULL DEFAULT clock_timestamp();

CREATE INDEX idx_c2g_workspace_lifecycle_abandoned
    ON public.msg_journal_c2g_parent_authority_intent (group_id, reserved_at)
    WHERE state IN ('reserved','held') AND token LIKE 'workspace-lifecycle:%';
