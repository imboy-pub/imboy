DO $rollback$
BEGIN
    LOCK TABLE public.organization IN ACCESS EXCLUSIVE MODE;
    LOCK TABLE public.enterprise_internal_request_nonce IN SHARE ROW EXCLUSIVE MODE;
    IF EXISTS (SELECT 1 FROM public.enterprise_nonce_wal_cutover WHERE epoch IS NOT NULL) THEN
        RAISE EXCEPTION 'Cannot remove Organization lifecycle fence after enterprise nonce cutover'
            USING ERRCODE='55000';
    END IF;
    EXECUTE $definition$
CREATE OR REPLACE FUNCTION public.fn_organization_channel_lifecycle_fence()
RETURNS trigger LANGUAGE plpgsql SET search_path=pg_catalog,public AS $$
BEGIN
    IF TG_OP = 'UPDATE' AND OLD.status IS NOT DISTINCT FROM NEW.status THEN
        RETURN NEW;
    END IF;
    IF current_setting('imboy.organization_lifecycle_revision', true) IS DISTINCT FROM OLD.id::text
        AND EXISTS (
            SELECT 1 FROM public.workspace w
            JOIN public.channel c ON c.workspace_id = w.id AND c.scope = 'workspace'
            WHERE w.organization_id = OLD.id AND c.journal_feed_owned
        ) THEN
        RAISE EXCEPTION 'prepare Organization lifecycle revision before changing owned channel authority'
            USING ERRCODE='55000';
    END IF;
    IF TG_OP = 'DELETE' THEN RETURN OLD; END IF;
    RETURN NEW;
END
$$;
$definition$;
END
$rollback$;
