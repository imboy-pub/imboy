LOCK TABLE public.channel_message IN ACCESS EXCLUSIVE MODE;
DO $$
BEGIN
    IF EXISTS (SELECT 1 FROM public.channel_message WHERE journal_publish_sha256 IS NOT NULL) THEN
        RAISE EXCEPTION 'Cannot downgrade channel messages with Journal publish history' USING ERRCODE='55000';
    END IF;
END
$$;
ALTER TABLE public.channel_message DROP COLUMN journal_publish_sha256;
