SET LOCAL lock_timeout = '5s';
LOCK TABLE public.customer_service_visit_token IN ACCESS EXCLUSIVE MODE;
DO $$
BEGIN
    IF EXISTS (SELECT 1 FROM public.customer_service_visit_token WHERE journal_widget_owned) THEN
        RAISE EXCEPTION 'cannot remove the fence for a Journal-owned widget token' USING ERRCODE='55000';
    END IF;
END
$$;
DROP TRIGGER trg_cs_journal_widget_token_fence ON public.customer_service_visit_token;
DROP FUNCTION public.fn_cs_journal_widget_token_fence();
ALTER TABLE public.customer_service_visit_token DROP COLUMN journal_widget_owned;
