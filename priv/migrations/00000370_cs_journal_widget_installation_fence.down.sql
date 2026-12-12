SET LOCAL lock_timeout = '5s';
LOCK TABLE public.customer_service_widget_installation IN ACCESS EXCLUSIVE MODE;
DO $$
BEGIN
    IF EXISTS (SELECT 1 FROM public.customer_service_widget_installation
            WHERE journal_widget_workspace_id IS NOT NULL) THEN
        RAISE EXCEPTION 'cannot remove the fence for a Journal-owned widget installation'
            USING ERRCODE='55000';
    END IF;
END
$$;
DROP TRIGGER trg_cs_journal_widget_installation_fence ON public.customer_service_widget_installation;
DROP FUNCTION public.fn_cs_journal_widget_installation_fence();
ALTER TABLE public.customer_service_widget_installation DROP COLUMN journal_widget_workspace_id;
