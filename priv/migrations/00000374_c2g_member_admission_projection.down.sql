SET LOCAL lock_timeout = '5s';

DO $$
BEGIN
    -- Refuse a busy downgrade instead of racing a staged intent or projection.
    LOCK TABLE public.msg_journal_c2g_member_admission_intent
        IN ACCESS EXCLUSIVE MODE NOWAIT;
    IF EXISTS (SELECT 1 FROM public.msg_journal_c2g_member_admission_intent) THEN
        RAISE EXCEPTION 'cannot downgrade with staged member admission intents'
            USING ERRCODE = '55000';
    END IF;
END
$$;

DROP FUNCTION public.fn_msg_journal_c2g_project_member_admission(bigint,bigint,bigint,text,bigint);
DROP TABLE public.msg_journal_c2g_member_admission_intent;
