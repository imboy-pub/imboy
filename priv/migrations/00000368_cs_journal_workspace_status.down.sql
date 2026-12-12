SET LOCAL lock_timeout = '5s';
LOCK TABLE public.workspace, public.enterprise_conversation IN ACCESS EXCLUSIVE MODE NOWAIT;

DO $$
BEGIN
    IF EXISTS (SELECT 1 FROM public.workspace WHERE journal_cs_policy_guarded)
       OR EXISTS (SELECT 1 FROM public.enterprise_conversation
                  WHERE journal_cs_owned OR journal_cs_enrollment_id IS NOT NULL) THEN
        RAISE EXCEPTION 'cannot remove the Workspace status fence while customer-service authority is enrolled'
            USING ERRCODE='55000';
    END IF;
END
$$;

DROP TRIGGER trg_cs_journal_workspace_status_fence ON public.workspace;
DROP FUNCTION public.fn_cs_journal_workspace_status_fence();
