DO $$
BEGIN
    LOCK TABLE public.workspace_journal_departure IN ACCESS EXCLUSIVE MODE;
    IF EXISTS (SELECT 1 FROM public.workspace_journal_departure WHERE NOT completed) THEN
        RAISE EXCEPTION 'cannot remove pending workspace Journal departures' USING ERRCODE='55000';
    END IF;
END
$$;
DROP TABLE public.workspace_journal_departure;
