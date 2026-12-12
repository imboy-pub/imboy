CREATE FUNCTION public.fn_organization_channel_member_fence()
RETURNS trigger LANGUAGE plpgsql SET search_path=pg_catalog,public AS $$
DECLARE
    old_org bigint;
    old_user bigint;
    new_org bigint;
    new_user bigint;
BEGIN
    IF TG_OP = 'UPDATE' AND OLD.organization_id IS NOT DISTINCT FROM NEW.organization_id
        AND OLD.user_id IS NOT DISTINCT FROM NEW.user_id
        AND OLD.status IS NOT DISTINCT FROM NEW.status
        AND OLD.role IS NOT DISTINCT FROM NEW.role THEN
        RETURN NEW;
    END IF;
    IF TG_OP <> 'INSERT' AND OLD.status = 'active' THEN
        old_org := OLD.organization_id;
        old_user := OLD.user_id;
    END IF;
    IF TG_OP <> 'DELETE' AND NEW.status = 'active' THEN
        new_org := NEW.organization_id;
        new_user := NEW.user_id;
    END IF;
    PERFORM id FROM public.organization
    WHERE id IN (old_org, new_org) ORDER BY id FOR NO KEY UPDATE;
    IF EXISTS (
        SELECT 1 FROM (VALUES (old_org,old_user), (new_org,new_user)) AS m(org_id,user_id)
        JOIN public.workspace w ON w.organization_id = m.org_id
        JOIN public.channel c ON c.workspace_id = w.id AND c.scope = 'workspace' AND c.journal_feed_owned
        WHERE current_setting('imboy.organization_member_revision_' || m.org_id::text || '_' || m.user_id::text,
            true) IS DISTINCT FROM 'yes'
    ) THEN
        RAISE EXCEPTION 'prepare Organization member revision before changing owned channel authority'
            USING ERRCODE='55000';
    END IF;
    IF TG_OP = 'DELETE' THEN RETURN OLD; END IF;
    RETURN NEW;
END
$$;

CREATE TRIGGER trg_organization_channel_member_fence
BEFORE INSERT OR DELETE OR UPDATE OF organization_id,user_id,role,status ON public.organization_member
FOR EACH ROW EXECUTE FUNCTION public.fn_organization_channel_member_fence();
