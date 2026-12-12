DO $$
BEGIN
    LOCK TABLE public.organization_journal_departure IN ACCESS EXCLUSIVE MODE;
    IF EXISTS (SELECT 1 FROM public.organization_journal_departure WHERE NOT completed) THEN
        RAISE EXCEPTION 'cannot remove pending organization Journal departures' USING ERRCODE='55000';
    END IF;
END
$$;

DROP TABLE public.organization_journal_departure;
