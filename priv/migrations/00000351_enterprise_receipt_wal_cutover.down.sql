DO $$
BEGIN
    LOCK TABLE public.enterprise_internal_idempotency IN ACCESS EXCLUSIVE MODE;
    IF EXISTS (SELECT 1 FROM public.enterprise_receipt_wal_cutover WHERE epoch IS NOT NULL) THEN
        RAISE EXCEPTION 'Cannot remove an active enterprise receipt fence' USING ERRCODE = '55000';
    END IF;
    DROP TRIGGER trg_complete_external_enterprise_receipt_admission ON public.enterprise_external_receipt_admission;
    DROP FUNCTION public.fn_complete_external_enterprise_receipt_admission();
    DROP FUNCTION public.fn_admit_external_enterprise_receipt_tx(bigint,text,bigint,bigint,bigint,text,bigint,text,text);
    DROP FUNCTION public.fn_external_enterprise_receipt_committed_expiry(bigint,text,bigint,bigint,bigint,text,bigint,text,text);
    DROP FUNCTION public.fn_record_external_enterprise_receipt_outcome(bigint,text,bigint,bigint,bigint,text,bigint,text,text);
    DROP TABLE public.enterprise_external_receipt_outcome;
    DROP FUNCTION public.fn_enterprise_receipt_transaction_state(bigint,text,bigint);
    DROP FUNCTION public.fn_enterprise_receipt_primary_identity(bigint);
    DROP FUNCTION public.fn_enterprise_receipt_snapshot_page(bigint,bigint,text,bigint,text,integer);
    DROP FUNCTION public.fn_enterprise_receipt_snapshot_state();
    DROP FUNCTION public.fn_seal_enterprise_receipt_snapshot(bigint,bigint,bytea);
    DROP FUNCTION public.fn_fence_enterprise_receipt_pg();
    DROP TRIGGER trg_00_enterprise_receipt_pg_write_guard ON public.enterprise_internal_idempotency;
    DROP TRIGGER trg_00_enterprise_receipt_pg_truncate_guard ON public.enterprise_internal_idempotency;
    DROP FUNCTION public.fn_enterprise_receipt_pg_write_guard();
    DROP TABLE public.enterprise_external_receipt_admission;
    DROP TABLE public.enterprise_receipt_wal_cutover;
END
$$;
