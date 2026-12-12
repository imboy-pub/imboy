SET LOCAL lock_timeout = '5s';
LOCK TABLE public.workspace, public.customer_service_widget_installation
    IN ACCESS EXCLUSIVE MODE NOWAIT;
DO $$
BEGIN
    IF EXISTS (SELECT 1 FROM public.customer_service_widget_installation
               WHERE journal_widget_workspace_id IS NOT NULL) THEN
        RAISE EXCEPTION 'cannot remove the default Workspace fence while Widget authority is owned'
            USING ERRCODE='55000';
    END IF;
END
$$;
DROP TRIGGER trg_cs_journal_widget_default_workspace ON public.workspace;
DROP FUNCTION public.fn_cs_journal_widget_default_workspace();
DROP INDEX public.i_cswi_journal_owned_org;

CREATE OR REPLACE FUNCTION public.fn_cs_journal_widget_installation_fence() RETURNS trigger
LANGUAGE plpgsql SET search_path=pg_catalog,public AS $$
BEGIN
    IF TG_OP='INSERT' THEN
        IF NEW.journal_widget_workspace_id IS NOT NULL THEN
            RAISE EXCEPTION 'widget installation must be enrolled after creation' USING ERRCODE='55000';
        END IF;
        RETURN NEW;
    END IF;
    IF TG_OP='DELETE' THEN
        IF OLD.journal_widget_workspace_id IS NOT NULL THEN
            RAISE EXCEPTION 'cannot remove a Journal-owned widget installation' USING ERRCODE='55000';
        END IF;
        RETURN OLD;
    END IF;
    IF (OLD.journal_widget_workspace_id IS NOT NULL AND OLD.journal_widget_workspace_id
            IS DISTINCT FROM NEW.journal_widget_workspace_id) OR
       ((OLD.journal_widget_workspace_id IS NOT NULL OR NEW.journal_widget_workspace_id IS NOT NULL) AND
        (OLD.id,OLD.organization_id,OLD.public_widget_id)
        IS DISTINCT FROM (NEW.id,NEW.organization_id,NEW.public_widget_id)) THEN
        RAISE EXCEPTION 'cannot change a Journal-owned widget installation binding' USING ERRCODE='55000';
    END IF;
    IF OLD.journal_widget_workspace_id IS NULL AND NEW.journal_widget_workspace_id IS NOT NULL
       AND (OLD.status <> 'active' OR NEW.status <> 'active' OR
            OLD.revoked_at IS NOT NULL OR NEW.revoked_at IS NOT NULL) THEN
        RAISE EXCEPTION 'cannot enroll a revoked widget installation' USING ERRCODE='55000';
    END IF;
    IF OLD.journal_widget_workspace_id IS NULL AND NEW.journal_widget_workspace_id IS NOT NULL
       AND NEW.journal_widget_workspace_id IS DISTINCT FROM (
           SELECT min(w.id) FROM public.workspace w WHERE w.organization_id = OLD.organization_id
               AND w.status = 'active'
       ) THEN
        RAISE EXCEPTION 'widget installation must enroll against the current default workspace'
            USING ERRCODE='55000';
    END IF;
    IF OLD.journal_widget_workspace_id IS DISTINCT FROM NEW.journal_widget_workspace_id OR
       (OLD.journal_widget_workspace_id IS NOT NULL AND
        (OLD.status,OLD.revoked_at) IS DISTINCT FROM (NEW.status,NEW.revoked_at)) THEN
        IF current_setting('imboy.cs_widget_installation_prepared',true) IS DISTINCT FROM
           concat_ws(':',OLD.organization_id,OLD.id) OR OLD.status='revoked' THEN
            RAISE EXCEPTION 'widget installation authority change requires a prepared revision'
                USING ERRCODE='55000';
        END IF;
    END IF;
    RETURN NEW;
END
$$;
