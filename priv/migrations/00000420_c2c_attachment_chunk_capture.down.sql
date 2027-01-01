-- Restore the migration 414 definition and its original ACL. No data is changed.
REVOKE EXECUTE ON FUNCTION public.fn_c2c_attachment_capture() FROM v5_app_runtime;
CREATE OR REPLACE FUNCTION public.fn_c2c_attachment_capture() RETURNS trigger
LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog, pg_temp AS $$
DECLARE
    conversation text := 'c2c:'||least(NEW.from_id,NEW.to_id)||':'||greatest(NEW.from_id,NEW.to_id);
    body text := NEW.payload::text;
BEGIN
    IF TG_ARGV[0]='archive' THEN
        IF NEW.conv_key IS DISTINCT FROM conversation THEN RETURN NEW; END IF;
    ELSIF TG_ARGV[0]='staging' THEN
        IF jsonb_typeof(NEW.payload)='string' THEN body := NEW.payload #>> '{}'; END IF;
    END IF;
    INSERT INTO public.c2c_attachment_ref
    SELECT a.id, NEW.to_id, conversation, NEW.msg_id, NEW.conv_seq
    FROM public.attachment a
    WHERE a.path=public.fn_c2c_attachment_key(body)
      AND a.scope='c2c' AND a.scope_ref=conversation AND a.creator_user_id=NEW.from_id
    ON CONFLICT DO NOTHING;
    RETURN NEW;
END $$;
