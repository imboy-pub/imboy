DO $$
BEGIN
    IF EXISTS (SELECT 1 FROM public.group_schedule_remind WHERE journal_reserved_at IS NOT NULL) THEN
        RAISE EXCEPTION 'cannot remove reminder WAL ownership while reservations exist';
    END IF;
END
$$;

ALTER TABLE public.group_schedule_remind
    DROP CONSTRAINT group_schedule_remind_journal_registration,
    DROP COLUMN journal_registered_at,
    DROP COLUMN journal_reserved_at;
