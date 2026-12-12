SET LOCAL lock_timeout = '5s';
LOCK TABLE public.workspace, public.enterprise_conversation, public.enterprise_retention_policy
    IN ACCESS EXCLUSIVE MODE NOWAIT;
DO $$
BEGIN
    IF EXISTS (SELECT 1 FROM public.workspace WHERE journal_cs_policy_guarded)
       OR EXISTS (SELECT 1 FROM public.enterprise_conversation
                  WHERE journal_cs_owned OR journal_cs_enrollment_id IS NOT NULL) THEN
        RAISE EXCEPTION 'cannot drop authority fences for enrolled customer-service policy or consent'
            USING ERRCODE='55000';
    END IF;
END
$$;

DROP TRIGGER trg_cs_journal_retention_policy_fence ON public.enterprise_retention_policy;
DROP FUNCTION public.fn_cs_journal_retention_policy_fence();
DROP TRIGGER trg_cs_journal_conversation_consent_fence ON public.enterprise_conversation;
DROP FUNCTION public.fn_cs_journal_conversation_consent_fence();
DROP TRIGGER trg_cs_journal_policy_workspace_sticky ON public.workspace;
DROP FUNCTION public.fn_cs_journal_policy_workspace_sticky();
ALTER TABLE public.workspace DROP COLUMN journal_cs_policy_guarded;
