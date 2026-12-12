-- Preserve the identity of the original publish across edits and PG checkpoint replay.
ALTER TABLE public.channel_message ADD COLUMN journal_publish_sha256 bytea;
ALTER TABLE public.channel_message ADD CONSTRAINT ck_channel_journal_publish_sha256
    CHECK (journal_publish_sha256 IS NULL OR octet_length(journal_publish_sha256) = 32);
