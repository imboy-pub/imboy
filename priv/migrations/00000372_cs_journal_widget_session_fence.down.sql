SET LOCAL lock_timeout = '5s';
LOCK TABLE public.customer_service_session IN ACCESS EXCLUSIVE MODE;
DO $$
BEGIN
    IF EXISTS (SELECT 1 FROM public.customer_service_session WHERE journal_widget_authority) THEN
        RAISE EXCEPTION 'cannot remove the fence for a Journal-owned widget session'
            USING ERRCODE='55000';
    END IF;
END
$$;
DROP TRIGGER trg_cs_journal_widget_session_fence ON public.customer_service_session;
DROP FUNCTION public.fn_cs_journal_widget_session_fence();
ALTER TABLE public.customer_service_session DROP COLUMN journal_widget_authority;
