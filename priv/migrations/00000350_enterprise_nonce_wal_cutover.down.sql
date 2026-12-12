DO $$
BEGIN
    LOCK TABLE public.enterprise_internal_request_nonce IN ACCESS EXCLUSIVE MODE;
    IF EXISTS (SELECT 1 FROM public.enterprise_nonce_wal_cutover WHERE epoch IS NOT NULL) THEN
        RAISE EXCEPTION 'Cannot remove an active enterprise nonce fence' USING ERRCODE = '55000';
    END IF;

    DROP TRIGGER trg_00_enterprise_nonce_pg_write_guard ON public.enterprise_internal_request_nonce;
    DROP FUNCTION public.fn_enterprise_nonce_pg_write_guard();
    DROP FUNCTION public.fn_fence_enterprise_nonce_pg();
    DROP FUNCTION public.fn_enterprise_nonce_authority();
    DROP FUNCTION public.fn_enterprise_nonce_authority_for_revocation();
    DROP TABLE public.enterprise_nonce_wal_cutover;
END
$$;
