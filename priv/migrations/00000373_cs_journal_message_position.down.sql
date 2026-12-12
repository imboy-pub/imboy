SET LOCAL lock_timeout = '5s';

-- Dropping populated position data could make a verified, reclaimed prefix
-- unrecoverable even though the canonical message is retained.
DO $$
BEGIN
    LOCK TABLE public.cs_journal_message_position IN ACCESS EXCLUSIVE MODE;
    IF EXISTS (SELECT 1 FROM public.cs_journal_message_position) THEN
        RAISE EXCEPTION 'cannot discard populated CS Journal message positions' USING ERRCODE = '55000';
    END IF;
END
$$;

DROP TABLE public.cs_journal_message_position;
