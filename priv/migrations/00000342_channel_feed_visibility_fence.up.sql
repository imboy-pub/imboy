CREATE FUNCTION public.fn_channel_feed_visibility_fence()
RETURNS trigger LANGUAGE plpgsql SET search_path=pg_catalog,public AS $$
BEGIN
    IF OLD.journal_feed_owned AND OLD.scope = 'personal'
        AND (OLD.visibility IS DISTINCT FROM NEW.visibility OR OLD.access_type IS DISTINCT FROM NEW.access_type)
        AND current_setting('imboy.channel_feed_status_change', true) IS DISTINCT FROM OLD.id::text THEN
        RAISE EXCEPTION 'channel visibility change requires Journal status preparation' USING ERRCODE='55000';
    END IF;
    RETURN NEW;
END
$$;

CREATE TRIGGER trg_channel_feed_visibility_fence
BEFORE UPDATE OF visibility,access_type ON public.channel
FOR EACH ROW EXECUTE FUNCTION public.fn_channel_feed_visibility_fence();
