CREATE FUNCTION public.fn_workspace_member_journal_revision_fence()
RETURNS trigger LANGUAGE plpgsql SET search_path=pg_catalog,public AS $$
DECLARE
    old_workspace bigint;
    old_user bigint;
    new_workspace bigint;
    new_user bigint;
    revision_context text := current_setting('imboy.workspace_member_revision', true);
BEGIN
    IF TG_OP = 'UPDATE' AND OLD.workspace_id IS NOT DISTINCT FROM NEW.workspace_id
        AND OLD.user_id IS NOT DISTINCT FROM NEW.user_id
        AND OLD.status IS NOT DISTINCT FROM NEW.status THEN
        RETURN NEW;
    END IF;

    IF TG_OP <> 'INSERT' AND OLD.status = 'active' THEN
        old_workspace := OLD.workspace_id;
        old_user := OLD.user_id;
    END IF;
    IF TG_OP <> 'DELETE' AND NEW.status = 'active' THEN
        new_workspace := NEW.workspace_id;
        new_user := NEW.user_id;
    END IF;

    PERFORM id FROM public.workspace
    WHERE id IN (old_workspace, new_workspace) ORDER BY id FOR UPDATE;

    IF EXISTS (
        SELECT 1
        FROM (VALUES (old_workspace,old_user), (new_workspace,new_user)) AS member(workspace_id,user_id)
        JOIN public.channel c ON c.workspace_id=member.workspace_id AND c.scope='workspace' AND c.journal_feed_owned
        WHERE revision_context IS DISTINCT FROM member.workspace_id::text || ':' || member.user_id::text
    ) THEN
        RAISE EXCEPTION 'prepare owned Workspace membership revision before changing eligibility'
            USING ERRCODE='55000';
    END IF;

    IF TG_OP = 'DELETE' THEN RETURN OLD; END IF;
    RETURN NEW;
END
$$;

CREATE TRIGGER trg_workspace_member_journal_revision_fence
BEFORE INSERT OR DELETE OR UPDATE OF workspace_id,user_id,status ON public.workspace_member
FOR EACH ROW EXECUTE FUNCTION public.fn_workspace_member_journal_revision_fence();
