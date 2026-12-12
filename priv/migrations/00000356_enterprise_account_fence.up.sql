CREATE FUNCTION public.fn_enterprise_account_fence()
RETURNS trigger LANGUAGE plpgsql SET search_path=pg_catalog,public AS $$
BEGIN
    IF TG_OP = 'UPDATE' THEN
        IF (OLD.status,OLD.account_type) IS NOT DISTINCT FROM (NEW.status,NEW.account_type)
            OR (OLD.status IS DISTINCT FROM 1 AND NEW.status IS DISTINCT FROM 1) THEN
            RETURN NEW;
        END IF;
    ELSIF TG_OP = 'DELETE' AND OLD.status IS DISTINCT FROM 1 THEN
        RETURN OLD;
    END IF;

    IF coalesce(public.fn_enterprise_nonce_authority_for_revocation(),-1) <> 0 THEN
        IF TG_OP = 'TRUNCATE' THEN
            RAISE EXCEPTION 'Cannot truncate accounts under Journal authority' USING ERRCODE='55000';
        END IF;
        IF current_setting('imboy.enterprise_account_' || OLD.id::text,true) IS DISTINCT FROM 'yes' THEN
            RAISE EXCEPTION 'Prepare account revision before changing Journal authority' USING ERRCODE='55000';
        END IF;
    END IF;
    IF TG_OP = 'DELETE' THEN RETURN OLD; END IF;
    IF TG_OP = 'TRUNCATE' THEN RETURN NULL; END IF;
    RETURN NEW;
END
$$;

CREATE TRIGGER trg_enterprise_account_fence
BEFORE UPDATE OF status,account_type OR DELETE ON public."user"
FOR EACH ROW EXECUTE FUNCTION public.fn_enterprise_account_fence();

CREATE TRIGGER trg_enterprise_account_truncate_fence
BEFORE TRUNCATE ON public."user"
FOR EACH STATEMENT EXECUTE FUNCTION public.fn_enterprise_account_fence();
