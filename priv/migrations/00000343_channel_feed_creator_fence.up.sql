CREATE FUNCTION public.fn_channel_feed_creator_fence()
RETURNS trigger LANGUAGE plpgsql SET search_path=pg_catalog,public AS $$
BEGIN
    IF OLD.journal_feed_owned AND OLD.creator_uid IS DISTINCT FROM NEW.creator_uid THEN
        RAISE EXCEPTION 'owned channel creator cannot change outside Journal authority' USING ERRCODE='55000';
    END IF;
    RETURN NEW;
END
$$;

CREATE TRIGGER trg_channel_feed_creator_fence
BEFORE UPDATE OF creator_uid ON public.channel
FOR EACH ROW EXECUTE FUNCTION public.fn_channel_feed_creator_fence();
