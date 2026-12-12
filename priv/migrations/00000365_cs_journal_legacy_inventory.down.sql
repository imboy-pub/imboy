SET LOCAL lock_timeout = '5s';
LOCK TABLE public.enterprise_conversation, public.enterprise_message, public.cs_journal_legacy_inventory
    IN ACCESS EXCLUSIVE MODE NOWAIT;
DO $$
BEGIN
    IF EXISTS (SELECT 1 FROM public.enterprise_conversation
               WHERE journal_cs_enrollment_id IS NOT NULL OR journal_cs_owned) THEN
        RAISE EXCEPTION 'cannot remove the fence for enrolled or owned customer-service conversations'
            USING ERRCODE='55000';
    END IF;
END
$$;
DROP TRIGGER trg_cs_journal_canonical_write_fence ON public.enterprise_message;
DROP FUNCTION public.fn_cs_journal_canonical_write_fence();
DROP TRIGGER trg_cs_journal_inventory_immutable ON public.cs_journal_legacy_inventory;
DROP FUNCTION public.fn_cs_journal_inventory_immutable();
DROP TABLE public.cs_journal_legacy_inventory;
DROP TRIGGER trg_cs_journal_enrollment_guard ON public.enterprise_conversation;
DROP FUNCTION public.fn_cs_journal_enrollment_guard();
ALTER TABLE public.enterprise_conversation DROP CONSTRAINT ck_cs_journal_enrollment_shape,
    DROP COLUMN journal_cs_enrollment_id, DROP COLUMN journal_cs_enrollment_session_id,
    DROP COLUMN journal_cs_inventory_count;
