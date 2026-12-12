CREATE OR REPLACE FUNCTION public.fn_organization_channel_lifecycle_fence()
RETURNS trigger LANGUAGE plpgsql SET search_path=pg_catalog,public AS $$
BEGIN
    IF TG_OP = 'UPDATE' AND OLD.status IS NOT DISTINCT FROM NEW.status THEN
        RETURN NEW;
    END IF;
    IF current_setting('imboy.organization_lifecycle_revision', true) IS DISTINCT FROM OLD.id::text
        AND (EXISTS (
            SELECT 1 FROM public.workspace w
            JOIN public.channel c ON c.workspace_id = w.id AND c.scope = 'workspace'
            WHERE w.organization_id = OLD.id AND c.journal_feed_owned
        ) OR coalesce(public.fn_enterprise_nonce_authority_for_revocation(), -1) <> 0) THEN
        RAISE EXCEPTION 'prepare Organization lifecycle revision before changing Journal authority'
            USING ERRCODE='55000';
    END IF;
    IF TG_OP = 'DELETE' THEN RETURN OLD; END IF;
    RETURN NEW;
END
$$;
