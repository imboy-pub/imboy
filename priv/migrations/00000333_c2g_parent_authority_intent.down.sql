DO $$
BEGIN
    LOCK TABLE public.msg_journal_c2g_parent_authority_intent IN ACCESS EXCLUSIVE MODE;
    IF EXISTS (SELECT 1 FROM public.msg_journal_c2g_parent_authority_intent) THEN
        RAISE EXCEPTION 'cannot remove an initialized C2G parent authority ledger' USING ERRCODE='55000';
    END IF;
END
$$;
DROP TABLE public.msg_journal_c2g_parent_authority_intent;
