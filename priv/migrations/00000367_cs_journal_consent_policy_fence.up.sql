SET LOCAL lock_timeout = '5s';
LOCK TABLE public.workspace, public.enterprise_conversation, public.enterprise_retention_policy
    IN ACCESS EXCLUSIVE MODE NOWAIT;

ALTER TABLE public.workspace ADD COLUMN journal_cs_policy_guarded boolean NOT NULL DEFAULT false;

UPDATE public.workspace w SET journal_cs_policy_guarded=true
WHERE EXISTS (
    SELECT 1 FROM public.enterprise_conversation c
    WHERE (c.organization_id,c.workspace_id)=(w.organization_id,w.id)
      AND (c.journal_cs_owned OR c.journal_cs_enrollment_id IS NOT NULL)
);

CREATE FUNCTION public.fn_cs_journal_policy_workspace_sticky() RETURNS trigger
LANGUAGE plpgsql SET search_path=pg_catalog,public AS $$
BEGIN
    IF OLD.journal_cs_policy_guarded THEN
        IF TG_OP='DELETE' THEN
            RAISE EXCEPTION 'cannot remove a workspace with Journal customer-service policy authority' USING ERRCODE='55000';
        END IF;
        IF NOT NEW.journal_cs_policy_guarded OR
           (OLD.organization_id,OLD.id) IS DISTINCT FROM (NEW.organization_id,NEW.id) THEN
            RAISE EXCEPTION 'cannot move or disable Journal customer-service policy authority' USING ERRCODE='55000';
        END IF;
    END IF;
    IF TG_OP='DELETE' THEN RETURN OLD; END IF;
    RETURN NEW;
END
$$;

CREATE TRIGGER trg_cs_journal_policy_workspace_sticky
BEFORE DELETE OR UPDATE OF organization_id,id,journal_cs_policy_guarded ON public.workspace
FOR EACH ROW EXECUTE FUNCTION public.fn_cs_journal_policy_workspace_sticky();

CREATE FUNCTION public.fn_cs_journal_conversation_consent_fence() RETURNS trigger
LANGUAGE plpgsql SET search_path=pg_catalog,public AS $$
BEGIN
    IF (OLD.journal_cs_owned OR OLD.journal_cs_enrollment_id IS NOT NULL) AND
       (OLD.notice_version,OLD.consent_at,OLD.consent_subject,OLD.consent_evidence_kind)
       IS DISTINCT FROM
       (NEW.notice_version,NEW.consent_at,NEW.consent_subject,NEW.consent_evidence_kind) THEN
        RAISE EXCEPTION 'enrolled customer-service consent change requires an authority transition'
            USING ERRCODE='55000';
    END IF;
    RETURN NEW;
END
$$;

CREATE TRIGGER trg_cs_journal_conversation_consent_fence
BEFORE UPDATE OF notice_version,consent_at,consent_subject,consent_evidence_kind ON public.enterprise_conversation
FOR EACH ROW EXECUTE FUNCTION public.fn_cs_journal_conversation_consent_fence();

CREATE FUNCTION public.fn_cs_journal_retention_policy_fence() RETURNS trigger
LANGUAGE plpgsql SET search_path=pg_catalog,public AS $$
DECLARE
    guarded boolean;
BEGIN
    IF TG_OP='INSERT' THEN
        IF NEW.data_class='enterprise_message' THEN
            SELECT w.journal_cs_policy_guarded INTO guarded FROM public.workspace w
            WHERE (w.organization_id,w.id)=(NEW.organization_id,NEW.workspace_id) FOR SHARE;
            IF guarded AND current_setting('imboy.cs_journal_policy_prepared',true) IS DISTINCT FROM
                concat_ws(':',NEW.organization_id,NEW.workspace_id,NEW.id,NEW.version,NEW.retention_days) THEN
                RAISE EXCEPTION 'customer-service retention insert requires a prepared Journal policy revision'
                    USING ERRCODE='55000';
            END IF;
        END IF;
        RETURN NEW;
    END IF;

    IF TG_OP='DELETE' THEN
        IF OLD.data_class='enterprise_message' THEN
            SELECT w.journal_cs_policy_guarded INTO guarded FROM public.workspace w
            WHERE (w.organization_id,w.id)=(OLD.organization_id,OLD.workspace_id) FOR SHARE;
            IF guarded THEN
                RAISE EXCEPTION 'cannot delete a Journal customer-service retention policy'
                    USING ERRCODE='55000';
            END IF;
        END IF;
        RETURN OLD;
    END IF;

    IF (OLD.organization_id,OLD.workspace_id,OLD.data_class,OLD.id,OLD.version,OLD.retention_days,
        OLD.trigger_event,OLD.effective_at)
       IS DISTINCT FROM
       (NEW.organization_id,NEW.workspace_id,NEW.data_class,NEW.id,NEW.version,NEW.retention_days,
        NEW.trigger_event,NEW.effective_at) THEN
        SELECT bool_or(locked.journal_cs_policy_guarded) INTO guarded FROM (
            SELECT w.journal_cs_policy_guarded FROM public.workspace w
            WHERE (OLD.data_class='enterprise_message' AND (w.organization_id,w.id)=(OLD.organization_id,OLD.workspace_id))
               OR (NEW.data_class='enterprise_message' AND (w.organization_id,w.id)=(NEW.organization_id,NEW.workspace_id))
            ORDER BY w.organization_id,w.id FOR SHARE
        ) AS locked;
        IF guarded THEN
            RAISE EXCEPTION 'Journal customer-service retention policies require a new fenced version'
                USING ERRCODE='55000';
        END IF;
    END IF;
    RETURN NEW;
END
$$;

CREATE TRIGGER trg_cs_journal_retention_policy_fence
BEFORE INSERT OR DELETE OR UPDATE OF organization_id,workspace_id,data_class,id,version,retention_days,trigger_event,effective_at
ON public.enterprise_retention_policy FOR EACH ROW EXECUTE FUNCTION public.fn_cs_journal_retention_policy_fence();
