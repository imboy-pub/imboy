ALTER TABLE public.group_schedule_remind
    ADD COLUMN journal_reserved_at timestamptz,
    ADD COLUMN journal_registered_at timestamptz,
    ADD CONSTRAINT group_schedule_remind_journal_registration
        CHECK (journal_registered_at IS NULL OR
               (journal_reserved_at IS NOT NULL AND journal_registered_at >= journal_reserved_at));

GRANT SELECT (journal_reserved_at, journal_registered_at),
      INSERT (journal_reserved_at),
      UPDATE (journal_registered_at)
ON public.group_schedule_remind TO v5_app_runtime;
