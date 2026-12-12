SET LOCAL lock_timeout = '5s';
ALTER TABLE public.customer_service_session
ADD COLUMN journal_widget_authority boolean NOT NULL DEFAULT false;

CREATE FUNCTION public.fn_cs_journal_widget_session_fence() RETURNS trigger
LANGUAGE plpgsql SET search_path=pg_catalog,public AS $$
DECLARE
    scope_id text;
BEGIN
    IF TG_OP='INSERT' THEN
        IF NEW.journal_widget_authority THEN
            RAISE EXCEPTION 'widget session must be enrolled after creation' USING ERRCODE='55000';
        END IF;
        RETURN NEW;
    END IF;
    IF TG_OP='DELETE' THEN
        IF OLD.journal_widget_authority THEN
            RAISE EXCEPTION 'cannot remove a Journal-owned widget session' USING ERRCODE='55000';
        END IF;
        RETURN OLD;
    END IF;
    IF (OLD.journal_widget_authority AND NOT NEW.journal_widget_authority) OR
       ((OLD.journal_widget_authority OR NEW.journal_widget_authority) AND
        (OLD.organization_id,OLD.workspace_id,OLD.conversation_id,OLD.id,OLD.contact_id)
        IS DISTINCT FROM
        (NEW.organization_id,NEW.workspace_id,NEW.conversation_id,NEW.id,NEW.contact_id)) THEN
        RAISE EXCEPTION 'cannot change a Journal-owned widget session binding' USING ERRCODE='55000';
    END IF;
    scope_id := concat_ws(':',OLD.organization_id,OLD.workspace_id,OLD.conversation_id,OLD.id);
    IF NOT OLD.journal_widget_authority AND NEW.journal_widget_authority THEN
        -- Do not wait after PostgreSQL has acquired the session row lock.
        IF NOT pg_try_advisory_xact_lock(hashtextextended(
            concat_ws(':','cs-conversation',OLD.organization_id,OLD.workspace_id,OLD.conversation_id),0
        )) THEN
            RAISE EXCEPTION 'widget session enrollment must retry under its conversation lock'
                USING ERRCODE='55000';
        END IF;
        IF (OLD.status,OLD.business_identity_id) IS DISTINCT FROM (NEW.status,NEW.business_identity_id)
           OR NOT EXISTS (
            SELECT 1 FROM public.enterprise_conversation c
            WHERE (c.organization_id,c.workspace_id,c.id)=(OLD.organization_id,OLD.workspace_id,OLD.conversation_id)
              AND c.journal_cs_owned AND c.journal_cs_enrollment_session_id=OLD.id
        ) THEN
            RAISE EXCEPTION 'widget session requires exact Journal conversation ownership'
                USING ERRCODE='55000';
        END IF;
    END IF;
    IF OLD.journal_widget_authority IS DISTINCT FROM NEW.journal_widget_authority OR
       (OLD.journal_widget_authority AND
        (OLD.status,OLD.business_identity_id) IS DISTINCT FROM (NEW.status,NEW.business_identity_id)) THEN
        IF current_setting('imboy.cs_widget_session_prepared',true) IS DISTINCT FROM scope_id OR
           (OLD.status='closed' AND OLD.status IS DISTINCT FROM NEW.status) THEN
            RAISE EXCEPTION 'widget session authority change requires a prepared revision'
                USING ERRCODE='55000';
        END IF;
    END IF;
    RETURN NEW;
END
$$;

CREATE TRIGGER trg_cs_journal_widget_session_fence
BEFORE INSERT OR DELETE OR UPDATE OF organization_id,workspace_id,conversation_id,id,contact_id,
    status,business_identity_id,journal_widget_authority ON public.customer_service_session
FOR EACH ROW EXECUTE FUNCTION public.fn_cs_journal_widget_session_fence();
