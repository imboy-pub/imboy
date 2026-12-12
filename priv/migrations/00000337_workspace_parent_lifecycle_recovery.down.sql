DO $$
BEGIN
    LOCK TABLE public.msg_journal_c2g_parent_authority_intent IN ACCESS EXCLUSIVE MODE;
    IF EXISTS (
        SELECT 1 FROM public.msg_journal_c2g_parent_authority_intent
        WHERE state IN ('reserved','held') AND token LIKE 'workspace-lifecycle:%'
    ) THEN
        RAISE EXCEPTION 'cannot remove recovery for a pending workspace lifecycle operation'
            USING ERRCODE='55000';
    END IF;
END
$$;

DROP INDEX public.idx_c2g_workspace_lifecycle_abandoned;
ALTER TABLE public.msg_journal_c2g_parent_authority_intent DROP COLUMN reserved_at;
