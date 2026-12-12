SET LOCAL lock_timeout = '5s';
LOCK TABLE public.enterprise_message_delivery IN ACCESS EXCLUSIVE MODE NOWAIT;
-- Prevent ownership activation from racing the check and fence removal.
LOCK TABLE public.enterprise_conversation IN SHARE MODE NOWAIT;

DO $$
BEGIN
    IF EXISTS (SELECT 1 FROM public.enterprise_conversation WHERE journal_cs_owned) THEN
        RAISE EXCEPTION 'cannot remove delivery ACK fence for Journal-owned customer-service conversations'
            USING ERRCODE='55000';
    END IF;
END
$$;

DROP TRIGGER IF EXISTS trg_cs_journal_delivery_ack_fence ON public.enterprise_message_delivery;
DROP FUNCTION IF EXISTS public.fn_cs_journal_delivery_ack_fence();
