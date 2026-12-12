-- Session triggers read conversation ownership after acquiring the session relation.
LOCK TABLE public.customer_service_session IN ACCESS EXCLUSIVE MODE;
ALTER TABLE public.enterprise_conversation ADD COLUMN journal_cs_owned boolean NOT NULL DEFAULT false;

CREATE FUNCTION public.fn_cs_journal_ownership_monotonic() RETURNS trigger
LANGUAGE plpgsql AS $$
BEGIN
    IF OLD.journal_cs_owned THEN
        IF TG_OP = 'DELETE' THEN
            RAISE EXCEPTION 'cannot delete a Journal-owned customer-service conversation' USING ERRCODE = '55000';
        END IF;
        IF NOT NEW.journal_cs_owned OR
           (OLD.organization_id, OLD.workspace_id, OLD.id) IS DISTINCT FROM
           (NEW.organization_id, NEW.workspace_id, NEW.id) THEN
            RAISE EXCEPTION 'cannot change Journal customer-service ownership' USING ERRCODE = '55000';
        END IF;
    END IF;
    IF TG_OP = 'DELETE' THEN RETURN OLD; END IF;
    RETURN NEW;
END
$$;

CREATE TRIGGER trg_cs_journal_ownership_monotonic
BEFORE DELETE OR UPDATE OF journal_cs_owned, organization_id, workspace_id, id
ON public.enterprise_conversation FOR EACH ROW
EXECUTE FUNCTION public.fn_cs_journal_ownership_monotonic();

CREATE FUNCTION public.fn_cs_journal_session_fence() RETURNS trigger
LANGUAGE plpgsql AS $$
DECLARE
    owned boolean;
BEGIN
    IF TG_OP = 'DELETE' OR
       (TG_OP = 'UPDATE' AND (OLD.organization_id, OLD.workspace_id, OLD.conversation_id, OLD.id)
         IS DISTINCT FROM (NEW.organization_id, NEW.workspace_id, NEW.conversation_id, NEW.id)) THEN
        SELECT c.journal_cs_owned INTO owned
        FROM public.enterprise_conversation c
        WHERE (c.organization_id, c.workspace_id, c.id) =
              (OLD.organization_id, OLD.workspace_id, OLD.conversation_id)
        FOR SHARE;
        IF owned THEN
            RAISE EXCEPTION 'cannot remove a Journal-owned customer-service session' USING ERRCODE = '55000';
        END IF;
        IF TG_OP = 'DELETE' THEN RETURN OLD; END IF;
    ELSIF TG_OP = 'UPDATE' AND (OLD.status, OLD.business_identity_id) IS NOT DISTINCT FROM
                             (NEW.status, NEW.business_identity_id) THEN
        RETURN NEW;
    END IF;

    SELECT c.journal_cs_owned INTO owned
    FROM public.enterprise_conversation c
    WHERE (c.organization_id, c.workspace_id, c.id) =
          (NEW.organization_id, NEW.workspace_id, NEW.conversation_id)
    FOR SHARE;

    IF owned AND current_setting('imboy.cs_journal_prepared_scope', true) IS DISTINCT FROM
                 concat_ws(':', NEW.organization_id, NEW.workspace_id, NEW.conversation_id) THEN
        RAISE EXCEPTION 'customer-service seat change requires a Journal revision' USING ERRCODE = '55000';
    END IF;
    RETURN NEW;
END
$$;

CREATE TRIGGER trg_cs_journal_session_fence
BEFORE INSERT OR DELETE OR UPDATE OF organization_id, workspace_id, conversation_id, id, status, business_identity_id
ON public.customer_service_session FOR EACH ROW EXECUTE FUNCTION public.fn_cs_journal_session_fence();
