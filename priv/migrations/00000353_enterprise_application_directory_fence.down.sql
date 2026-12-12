DO $$
BEGIN
    LOCK TABLE public.enterprise_directory_organization_source IN ACCESS EXCLUSIVE MODE;
    LOCK TABLE public.enterprise_internal_request_nonce IN SHARE ROW EXCLUSIVE MODE;
    IF EXISTS (SELECT 1 FROM public.enterprise_nonce_wal_cutover WHERE epoch IS NOT NULL) THEN
        RAISE EXCEPTION 'Cannot remove Application directory fence after enterprise nonce cutover'
            USING ERRCODE = '55000';
    END IF;
    DROP TRIGGER trg_enterprise_application_directory_truncate_fence ON public.enterprise_directory_organization_source;
    DROP TRIGGER trg_enterprise_application_directory_fence ON public.enterprise_directory_organization_source;
    DROP FUNCTION public.fn_enterprise_application_directory_fence();
END
$$;
