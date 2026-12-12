SET LOCAL lock_timeout = '5s';
LOCK TABLE public.workspace, public.customer_service_widget_installation
    IN ACCESS EXCLUSIVE MODE NOWAIT;

CREATE INDEX i_cswi_journal_owned_org ON public.customer_service_widget_installation (organization_id)
    WHERE journal_widget_workspace_id IS NOT NULL;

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
    IF OLD.journal_widget_workspace_id IS NULL AND NEW.journal_widget_workspace_id IS NOT NULL THEN
        PERFORM pg_advisory_xact_lock(hashtextextended('cs-widget-default-workspace:' || OLD.organization_id::text, 0));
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

CREATE FUNCTION public.fn_cs_journal_widget_default_workspace() RETURNS trigger
LANGUAGE plpgsql SET search_path=pg_catalog,public AS $$
DECLARE
    old_org bigint;
    old_id bigint;
    new_org bigint;
    new_id bigint;
    scope_org bigint;
    current_min bigint;
    remaining_min bigint;
    prospective_min bigint;
BEGIN
    IF TG_OP='UPDATE' AND (OLD.organization_id,OLD.id,OLD.status)
        IS NOT DISTINCT FROM (NEW.organization_id,NEW.id,NEW.status) THEN
        RETURN NEW;
    END IF;
    IF TG_OP<>'INSERT' AND OLD.status='active' THEN
        old_org := OLD.organization_id;
        old_id := OLD.id;
    END IF;
    IF TG_OP<>'DELETE' AND NEW.status='active' THEN
        new_org := NEW.organization_id;
        new_id := NEW.id;
    END IF;

    FOR scope_org IN SELECT DISTINCT org FROM (VALUES (old_org),(new_org)) scope(org)
                     WHERE org IS NOT NULL ORDER BY org
    LOOP
        PERFORM pg_advisory_xact_lock(hashtextextended('cs-widget-default-workspace:' || scope_org::text, 0));
        IF EXISTS (SELECT 1 FROM public.customer_service_widget_installation i
                   WHERE i.organization_id=scope_org AND i.journal_widget_workspace_id IS NOT NULL) THEN
            SELECT min(w.id), min(w.id) FILTER (WHERE scope_org IS DISTINCT FROM old_org OR w.id<>old_id)
                INTO current_min, remaining_min
            FROM public.workspace w WHERE w.organization_id=scope_org AND w.status='active';
            prospective_min := LEAST(remaining_min, CASE WHEN scope_org=new_org THEN new_id END);
            IF current_min IS DISTINCT FROM prospective_min AND
               current_setting('imboy.cs_widget_default_prepared_' || scope_org::text,true) IS DISTINCT FROM 'yes' THEN
                RAISE EXCEPTION 'changing the default Widget workspace requires a prepared Journal revision'
                    USING ERRCODE='55000';
            END IF;
        END IF;
    END LOOP;
    IF TG_OP='DELETE' THEN RETURN OLD; END IF;
    RETURN NEW;
END
$$;

CREATE TRIGGER trg_cs_journal_widget_default_workspace
BEFORE INSERT OR DELETE OR UPDATE OF organization_id,id,status ON public.workspace
FOR EACH ROW EXECUTE FUNCTION public.fn_cs_journal_widget_default_workspace();
