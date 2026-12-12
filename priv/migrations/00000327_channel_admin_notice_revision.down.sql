DO $$
BEGIN
    IF (SELECT is_called FROM public.channel_admin_notice_revision_seq) THEN
        RAISE EXCEPTION 'cannot reset issued channel administrator revisions';
    END IF;
END
$$;

DROP SEQUENCE public.channel_admin_notice_revision_seq;
