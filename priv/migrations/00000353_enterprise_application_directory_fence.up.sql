CREATE FUNCTION public.fn_enterprise_application_directory_fence()
RETURNS trigger LANGUAGE plpgsql SET search_path = pg_catalog AS $$
DECLARE
    affected_app bigint;
BEGIN
    IF TG_OP = 'TRUNCATE' THEN
        IF coalesce(public.fn_enterprise_nonce_authority_for_revocation(), -1) <> 0 THEN
            RAISE EXCEPTION 'Cannot truncate application organization mappings after Journal cutover'
                USING ERRCODE = '55000';
        END IF;
        RETURN NULL;
    END IF;

    IF TG_OP = 'UPDATE' AND
        (OLD.application_id, OLD.organization_id, OLD.external_organization_id, OLD.enabled, OLD.authorization_expires_at)
        IS NOT DISTINCT FROM
        (NEW.application_id, NEW.organization_id, NEW.external_organization_id, NEW.enabled, NEW.authorization_expires_at) THEN
        RETURN NEW;
    END IF;

    IF TG_OP = 'INSERT' THEN
        affected_app := NEW.application_id;
    ELSIF TG_OP = 'DELETE' THEN
        affected_app := OLD.application_id;
    ELSE
        affected_app := coalesce(NEW.application_id, OLD.application_id);
    END IF;

    IF affected_app IS NOT NULL
        AND coalesce(public.fn_enterprise_nonce_authority_for_revocation(), -1) <> 0 THEN
        IF TG_OP = 'UPDATE' AND OLD.application_id IS DISTINCT FROM NEW.application_id THEN
            RAISE EXCEPTION 'Cannot move a fenced directory mapping between Applications' USING ERRCODE = '55000';
        END IF;
        IF current_setting('imboy.enterprise_application_directory_revision', true)
            IS DISTINCT FROM affected_app::text THEN
            RAISE EXCEPTION 'Prepare Application directory revision before changing mapped authority'
                USING ERRCODE = '55000';
        END IF;
    END IF;
    IF TG_OP = 'DELETE' THEN RETURN OLD; END IF;
    RETURN NEW;
END
$$;

CREATE TRIGGER trg_enterprise_application_directory_fence
BEFORE INSERT OR UPDATE OR DELETE ON public.enterprise_directory_organization_source
FOR EACH ROW EXECUTE FUNCTION public.fn_enterprise_application_directory_fence();

CREATE TRIGGER trg_enterprise_application_directory_truncate_fence
BEFORE TRUNCATE ON public.enterprise_directory_organization_source
FOR EACH STATEMENT EXECUTE FUNCTION public.fn_enterprise_application_directory_fence();
