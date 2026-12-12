ALTER TABLE public.channel ADD COLUMN journal_feed_owned boolean NOT NULL DEFAULT false;

CREATE FUNCTION public.fn_channel_feed_ownership_monotonic()
RETURNS trigger LANGUAGE plpgsql SET search_path=pg_catalog,public AS $$
BEGIN
    IF TG_OP = 'DELETE' THEN
        IF OLD.journal_feed_owned THEN
            RAISE EXCEPTION 'channel feed ownership must survive channel deletion' USING ERRCODE='55000';
        END IF;
        RETURN OLD;
    END IF;
    IF OLD.journal_feed_owned AND NOT NEW.journal_feed_owned THEN
        RAISE EXCEPTION 'channel feed ownership cannot return to PostgreSQL' USING ERRCODE='55000';
    END IF;
    IF OLD.journal_feed_owned AND (OLD.scope IS DISTINCT FROM NEW.scope
        OR OLD.workspace_id IS DISTINCT FROM NEW.workspace_id) THEN
        RAISE EXCEPTION 'channel feed parent cannot change after ownership' USING ERRCODE='55000';
    END IF;
    IF OLD.journal_feed_owned AND OLD.access_type IS DISTINCT FROM NEW.access_type
        AND strpos(coalesce(current_setting('imboy.channel_feed_audiences', true),''),
                   ',' || OLD.id::text || ',') = 0 THEN
        RAISE EXCEPTION 'channel access type change requires Journal audience preparation' USING ERRCODE='55000';
    END IF;
    IF OLD.journal_feed_owned AND OLD.status IS DISTINCT FROM NEW.status
        AND current_setting('imboy.channel_feed_status_change', true) IS DISTINCT FROM OLD.id::text THEN
        RAISE EXCEPTION 'channel feed status change requires Journal revision preparation' USING ERRCODE='55000';
    END IF;
    RETURN NEW;
END
$$;

CREATE TRIGGER trg_channel_feed_ownership_monotonic
BEFORE DELETE OR UPDATE OF journal_feed_owned,status,scope,workspace_id,access_type ON public.channel
FOR EACH ROW EXECUTE FUNCTION public.fn_channel_feed_ownership_monotonic();

CREATE FUNCTION public.fn_channel_feed_write_fence()
RETURNS trigger LANGUAGE plpgsql SET search_path=pg_catalog,public AS $$
DECLARE
    target_channel bigint;
    owned boolean;
BEGIN
    IF TG_OP='UPDATE' AND NEW.channel_id IS DISTINCT FROM OLD.channel_id THEN
        RAISE EXCEPTION 'channel message cannot change its owning channel' USING ERRCODE='55000';
    END IF;
    IF TG_OP='DELETE' THEN target_channel := OLD.channel_id;
    ELSE target_channel := NEW.channel_id; END IF;

    -- Serialize source writes with an ownership update on the channel row.
    SELECT journal_feed_owned INTO owned
        FROM public.channel WHERE id=target_channel FOR SHARE;
    IF owned AND current_setting('imboy.channel_feed_projection', true) IS DISTINCT FROM target_channel::text THEN
        RAISE EXCEPTION 'channel feed write requires Journal projection' USING ERRCODE='55000';
    END IF;

    IF TG_OP='DELETE' THEN RETURN OLD; END IF;
    RETURN NEW;
END
$$;

CREATE TRIGGER trg_channel_feed_write_fence
BEFORE INSERT OR DELETE OR UPDATE OF id,channel_id,author_id,author_name,author_avatar,content,msg_type,payload,
    status,created_at,revoked,revoked_at,revoked_by,edited_at,moderation_version,update_seq ON public.channel_message
FOR EACH ROW EXECUTE FUNCTION public.fn_channel_feed_write_fence();

CREATE FUNCTION public.fn_workspace_feed_status_fence()
RETURNS trigger LANGUAGE plpgsql SET search_path=pg_catalog,public AS $$
BEGIN
    IF OLD.status IS DISTINCT FROM NEW.status
        AND current_setting('imboy.workspace_feed_status_change', true) IS DISTINCT FROM OLD.id::text
        AND EXISTS (SELECT 1 FROM public.channel
                    WHERE workspace_id=OLD.id AND scope='workspace' AND journal_feed_owned) THEN
        RAISE EXCEPTION 'workspace status change requires Journal feed revision preparation' USING ERRCODE='55000';
    END IF;
    RETURN NEW;
END
$$;

CREATE TRIGGER trg_workspace_feed_status_fence
BEFORE UPDATE OF status ON public.workspace
FOR EACH ROW EXECUTE FUNCTION public.fn_workspace_feed_status_fence();

CREATE FUNCTION public.fn_channel_feed_audience_fence()
RETURNS trigger LANGUAGE plpgsql SET search_path=pg_catalog,public AS $$
DECLARE
    target_channel bigint;
    owned boolean;
BEGIN
    IF TG_OP='UPDATE' AND NEW.channel_id IS DISTINCT FROM OLD.channel_id THEN
        RAISE EXCEPTION 'channel audience source cannot change its owning channel' USING ERRCODE='55000';
    END IF;
    IF TG_TABLE_NAME='channel_order' THEN
        IF TG_OP='INSERT' AND NEW.status<>1 THEN RETURN NEW; END IF;
        IF TG_OP='DELETE' AND OLD.status<>1 THEN RETURN OLD; END IF;
        IF TG_OP='UPDATE' AND OLD.status<>1 AND NEW.status<>1 THEN RETURN NEW; END IF;
    END IF;
    IF TG_OP='DELETE' THEN target_channel := OLD.channel_id;
    ELSE target_channel := NEW.channel_id; END IF;

    SELECT journal_feed_owned INTO owned FROM public.channel WHERE id=target_channel FOR SHARE;
    IF owned AND strpos(coalesce(current_setting('imboy.channel_feed_audiences', true),''),
                        ',' || target_channel::text || ',') = 0 THEN
        RAISE EXCEPTION 'channel audience change requires Journal revision preparation' USING ERRCODE='55000';
    END IF;
    IF TG_OP='DELETE' THEN RETURN OLD; END IF;
    RETURN NEW;
END
$$;

CREATE TRIGGER trg_channel_feed_audience_fence
BEFORE INSERT OR DELETE OR UPDATE OF channel_id,user_id,status,activation_version ON public.channel_subscription
FOR EACH ROW EXECUTE FUNCTION public.fn_channel_feed_audience_fence();

CREATE TRIGGER trg_channel_order_feed_audience_fence
BEFORE INSERT OR DELETE OR UPDATE OF channel_id,user_id,status,subscription_end_at ON public.channel_order
FOR EACH ROW EXECUTE FUNCTION public.fn_channel_feed_audience_fence();
