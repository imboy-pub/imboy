CREATE FUNCTION public.fn_enterprise_external_identity_fence()
RETURNS trigger LANGUAGE plpgsql SET search_path=pg_catalog,public AS $$
BEGIN
    IF TG_OP = 'UPDATE' AND
        (OLD.organization_id, OLD.source_kind, OLD.source_id, OLD.external_user_id, OLD.user_id, OLD.status)
        IS NOT DISTINCT FROM
        (NEW.organization_id, NEW.source_kind, NEW.source_id, NEW.external_user_id, NEW.user_id, NEW.status) THEN
        RETURN NULL;
    END IF;
    IF public.fn_enterprise_nonce_authority_for_revocation() = 0 THEN
        RETURN NULL;
    END IF;
    IF TG_OP = 'TRUNCATE' THEN
        RAISE EXCEPTION 'Cannot truncate external identities under Journal authority' USING ERRCODE='55000';
    END IF;
    IF TG_OP <> 'INSERT' AND OLD.status = 'active' AND
        current_setting('imboy.external_identity_' || OLD.organization_id::text || '_' ||
            OLD.source_kind || '_' || OLD.source_id::text, true) IS DISTINCT FROM 'yes' THEN
        RAISE EXCEPTION 'Prepare old external identity scope before changing Journal authority' USING ERRCODE='55000';
    END IF;
    IF TG_OP <> 'DELETE' AND NEW.status = 'active' AND
        current_setting('imboy.external_identity_' || NEW.organization_id::text || '_' ||
            NEW.source_kind || '_' || NEW.source_id::text, true) IS DISTINCT FROM 'yes' THEN
        RAISE EXCEPTION 'Prepare new external identity scope before changing Journal authority' USING ERRCODE='55000';
    END IF;
    RETURN NULL;
END
$$;

-- Generated source columns are available to AFTER triggers.
CREATE TRIGGER trg_enterprise_external_identity_fence
AFTER INSERT OR DELETE OR UPDATE ON public.enterprise_external_identity
FOR EACH ROW EXECUTE FUNCTION public.fn_enterprise_external_identity_fence();

CREATE TRIGGER trg_enterprise_external_identity_truncate_fence
BEFORE TRUNCATE ON public.enterprise_external_identity
FOR EACH STATEMENT EXECUTE FUNCTION public.fn_enterprise_external_identity_fence();
