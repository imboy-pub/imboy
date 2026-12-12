CREATE FUNCTION public.fn_channel_feed_workspace_binding_fence()
RETURNS trigger LANGUAGE plpgsql SET search_path=pg_catalog,public AS $$
BEGIN
    IF OLD.organization_id IS DISTINCT FROM NEW.organization_id AND EXISTS (
        SELECT 1 FROM public.channel
        WHERE workspace_id=OLD.id AND scope='workspace' AND journal_feed_owned
    ) THEN
        RAISE EXCEPTION 'workspace organization binding cannot change with an owned channel feed'
            USING ERRCODE='55000';
    END IF;
    RETURN NEW;
END
$$;

CREATE TRIGGER trg_channel_feed_workspace_binding_fence
BEFORE UPDATE OF organization_id ON public.workspace FOR EACH ROW
EXECUTE FUNCTION public.fn_channel_feed_workspace_binding_fence();

CREATE FUNCTION public.fn_channel_feed_workspace_member_fence()
RETURNS trigger LANGUAGE plpgsql SET search_path=pg_catalog,public AS $$
BEGIN
    IF TG_OP = 'UPDATE' AND NEW.status='active' AND NEW.workspace_id=OLD.workspace_id
        AND NEW.user_id=OLD.user_id THEN
        RETURN NEW;
    END IF;
    IF OLD.status='active' AND EXISTS (
        SELECT 1 FROM public.channel c
        JOIN public.workspace w ON w.id=c.workspace_id AND w.organization_id IS NULL
        JOIN public.channel_subscription s ON s.channel_id=c.id AND s.user_id=OLD.user_id
        WHERE c.workspace_id=OLD.workspace_id AND c.scope='workspace' AND c.journal_feed_owned AND s.status=1
    ) THEN
        RAISE EXCEPTION 'remove owned channel subscriptions before workspace member revocation'
            USING ERRCODE='55000';
    END IF;
    IF TG_OP = 'DELETE' THEN RETURN OLD; END IF;
    RETURN NEW;
END
$$;

CREATE TRIGGER trg_channel_feed_workspace_member_fence
BEFORE DELETE OR UPDATE OF workspace_id,user_id,status ON public.workspace_member FOR EACH ROW
EXECUTE FUNCTION public.fn_channel_feed_workspace_member_fence();
