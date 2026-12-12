SET LOCAL lock_timeout = '5s';
ALTER TABLE public.customer_service_visit_token
ADD COLUMN journal_widget_owned boolean NOT NULL DEFAULT false,
ADD CONSTRAINT ck_cs_journal_widget_token_shape CHECK (
    NOT journal_widget_owned OR (
        widget_installation_id IS NOT NULL AND token_digest ~ '^[0-9A-F]{64}$'
    )
);

CREATE FUNCTION public.fn_cs_journal_widget_token_fence() RETURNS trigger
LANGUAGE plpgsql SET search_path=pg_catalog,public AS $$
BEGIN
    IF TG_OP='INSERT' THEN
        IF NEW.journal_widget_owned THEN
            RAISE EXCEPTION 'widget token must be enrolled after issuance' USING ERRCODE='55000';
        END IF;
        RETURN NEW;
    END IF;
    IF TG_OP='DELETE' THEN
        IF OLD.journal_widget_owned THEN
            RAISE EXCEPTION 'cannot remove a Journal-owned widget token' USING ERRCODE='55000';
        END IF;
        RETURN OLD;
    END IF;
    IF (OLD.journal_widget_owned AND NOT NEW.journal_widget_owned) OR
       ((OLD.journal_widget_owned OR NEW.journal_widget_owned) AND
        (OLD.organization_id,OLD.widget_installation_id,OLD.id,OLD.contact_id,OLD.token_digest,OLD.expires_at)
        IS DISTINCT FROM
        (NEW.organization_id,NEW.widget_installation_id,NEW.id,NEW.contact_id,NEW.token_digest,NEW.expires_at)) THEN
        RAISE EXCEPTION 'cannot change a Journal-owned widget token binding' USING ERRCODE='55000';
    END IF;
    IF NOT OLD.journal_widget_owned AND NEW.journal_widget_owned
       AND (OLD.revoked_at IS NOT NULL OR NEW.revoked_at IS NOT NULL) THEN
        RAISE EXCEPTION 'cannot enroll a revoked widget token' USING ERRCODE='55000';
    END IF;
    IF OLD.journal_widget_owned IS DISTINCT FROM NEW.journal_widget_owned OR
       (OLD.journal_widget_owned AND OLD.revoked_at IS DISTINCT FROM NEW.revoked_at) THEN
        IF current_setting('imboy.cs_widget_token_prepared',true) IS DISTINCT FROM
           concat_ws(':',OLD.organization_id,OLD.widget_installation_id,OLD.id) OR
           (OLD.revoked_at IS NOT NULL AND OLD.revoked_at IS DISTINCT FROM NEW.revoked_at) THEN
            RAISE EXCEPTION 'widget token authority change requires a prepared revision' USING ERRCODE='55000';
        END IF;
    END IF;
    RETURN NEW;
END
$$;

CREATE TRIGGER trg_cs_journal_widget_token_fence
BEFORE INSERT OR DELETE OR UPDATE OF organization_id,widget_installation_id,id,contact_id,token_digest,
    expires_at,revoked_at,journal_widget_owned ON public.customer_service_visit_token
FOR EACH ROW EXECUTE FUNCTION public.fn_cs_journal_widget_token_fence();
