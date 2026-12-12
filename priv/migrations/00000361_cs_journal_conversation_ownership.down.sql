LOCK TABLE public.customer_service_session IN ACCESS EXCLUSIVE MODE;
LOCK TABLE public.enterprise_conversation IN ACCESS EXCLUSIVE MODE;
DO $$
BEGIN
    IF EXISTS (SELECT 1 FROM public.enterprise_conversation WHERE journal_cs_owned) THEN
        RAISE EXCEPTION 'cannot remove the fence while Journal owns customer-service conversations' USING ERRCODE = '55000';
    END IF;
END
$$;
DROP TRIGGER trg_cs_journal_session_fence ON public.customer_service_session;
DROP FUNCTION public.fn_cs_journal_session_fence();
DROP TRIGGER trg_cs_journal_ownership_monotonic ON public.enterprise_conversation;
DROP FUNCTION public.fn_cs_journal_ownership_monotonic();
ALTER TABLE public.enterprise_conversation DROP COLUMN journal_cs_owned;
