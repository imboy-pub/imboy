CREATE FUNCTION public.fn_channel_feed_workspace_posting_fence()
RETURNS trigger LANGUAGE plpgsql SET search_path=pg_catalog,public AS $$
BEGIN
    IF OLD.status <> 'active' THEN
        IF TG_OP = 'DELETE' THEN RETURN OLD; END IF;
        RETURN NEW;
    END IF;
    IF TG_OP = 'UPDATE' AND NEW.status = 'active' AND NEW.workspace_id = OLD.workspace_id
        AND NEW.user_id = OLD.user_id THEN
        RETURN NEW;
    END IF;
    IF EXISTS (
        SELECT 1
        FROM public.channel c
        JOIN public.workspace w ON w.id = c.workspace_id AND w.organization_id IS NULL
        WHERE c.workspace_id = OLD.workspace_id AND c.scope = 'workspace' AND c.journal_feed_owned
          AND (c.creator_uid = OLD.user_id OR EXISTS (
              SELECT 1 FROM public.channel_admin a
              WHERE a.channel_id = c.id AND a.user_id = OLD.user_id AND a.role BETWEEN 1 AND 3
          ))
    ) THEN
        RAISE EXCEPTION 'remove owned channel posting authority before workspace member revocation'
            USING ERRCODE = '55000';
    END IF;
    IF TG_OP = 'DELETE' THEN RETURN OLD; END IF;
    RETURN NEW;
END
$$;

CREATE TRIGGER trg_channel_feed_workspace_posting_fence
BEFORE DELETE OR UPDATE OF workspace_id,user_id,status ON public.workspace_member
FOR EACH ROW EXECUTE FUNCTION public.fn_channel_feed_workspace_posting_fence();
