SET LOCAL lock_timeout = '5s';
LOCK TABLE public.workspace, public.enterprise_conversation IN ACCESS EXCLUSIVE MODE NOWAIT;

CREATE FUNCTION public.fn_cs_journal_workspace_status_fence() RETURNS trigger
LANGUAGE plpgsql SET search_path=pg_catalog,public AS $$
BEGIN
    IF OLD.status IS DISTINCT FROM NEW.status AND
       (OLD.journal_cs_policy_guarded OR NEW.journal_cs_policy_guarded OR EXISTS (
           SELECT 1 FROM public.enterprise_conversation c
           WHERE (c.organization_id,c.workspace_id)=(OLD.organization_id,OLD.id)
             AND (c.journal_cs_owned OR c.journal_cs_enrollment_id IS NOT NULL)
       )) AND
       current_setting('imboy.cs_journal_workspace_prepared',true) IS DISTINCT FROM
           concat_ws(':',OLD.organization_id,OLD.id,NEW.status) THEN
        RAISE EXCEPTION 'customer-service Workspace status change requires a Journal revision'
            USING ERRCODE='55000';
    END IF;
    RETURN NEW;
END
$$;

CREATE TRIGGER trg_cs_journal_workspace_status_fence
BEFORE UPDATE OF status ON public.workspace
FOR EACH ROW EXECUTE FUNCTION public.fn_cs_journal_workspace_status_fence();
