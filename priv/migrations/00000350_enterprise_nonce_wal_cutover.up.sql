-- PG remains nonce authority until explicitly fenced by the cutover operator.
CREATE TABLE public.enterprise_nonce_wal_cutover (
    singleton boolean PRIMARY KEY CHECK (singleton),
    epoch bigint CHECK (epoch > 0),
    frozen_at timestamptz,
    total bigint CHECK (total >= 0),
    CHECK (
        (epoch IS NULL AND frozen_at IS NULL AND total IS NULL)
        OR (epoch IS NOT NULL AND frozen_at IS NOT NULL AND total IS NOT NULL)
    )
);
INSERT INTO public.enterprise_nonce_wal_cutover (singleton) VALUES (true);
REVOKE ALL ON TABLE public.enterprise_nonce_wal_cutover FROM PUBLIC;

-- Zero denotes PG ownership. Only a committed epoch on the primary permits
-- dispatch to Journal. Do not lock the marker here: writers then take the
-- nonce table lock, while the fence operator takes those locks in reverse.
CREATE FUNCTION public.fn_enterprise_nonce_authority()
RETURNS bigint
LANGUAGE sql SECURITY DEFINER SET search_path = pg_catalog
AS $$
    SELECT CASE
        WHEN pg_is_in_recovery() THEN NULL::bigint
        WHEN epoch IS NULL THEN 0::bigint
        WHEN epoch = txid_current_if_assigned() THEN NULL::bigint
        ELSE epoch
    END
    FROM public.enterprise_nonce_wal_cutover
    WHERE singleton
$$;
REVOKE ALL ON FUNCTION public.fn_enterprise_nonce_authority() FROM PUBLIC;
GRANT EXECUTE ON FUNCTION public.fn_enterprise_nonce_authority() TO v5_app_runtime;

-- Credential revocation must finish (including its PG commit) on the same
-- side of the fence from which it read authority. Match the operator's lock
-- order. Unlike ordinary admission, revocation takes no nonce-table DML.
CREATE FUNCTION public.fn_enterprise_nonce_authority_for_revocation()
RETURNS bigint
LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog
AS $$
DECLARE
    active_epoch bigint;
BEGIN
    IF pg_is_in_recovery() THEN
        RETURN NULL;
    END IF;
    LOCK TABLE public.enterprise_internal_request_nonce IN ROW EXCLUSIVE MODE;
    SELECT epoch INTO STRICT active_epoch
        FROM public.enterprise_nonce_wal_cutover WHERE singleton FOR SHARE;
    IF active_epoch = txid_current_if_assigned() THEN
        RETURN NULL;
    END IF;
    RETURN coalesce(active_epoch, 0);
END
$$;
REVOKE ALL ON FUNCTION public.fn_enterprise_nonce_authority_for_revocation() FROM PUBLIC;
GRANT EXECUTE ON FUNCTION public.fn_enterprise_nonce_authority_for_revocation() TO v5_app_runtime;

CREATE FUNCTION public.fn_enterprise_nonce_pg_write_guard()
RETURNS trigger LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog
AS $$
DECLARE
    active_epoch bigint;
BEGIN
    -- Inspect and lock the marker rather than trusting a possibly older snapshot.
    SELECT epoch INTO STRICT active_epoch
        FROM public.enterprise_nonce_wal_cutover WHERE singleton FOR SHARE;
    IF active_epoch IS NOT NULL THEN
        RAISE EXCEPTION 'Enterprise PG nonce authority is fenced' USING ERRCODE = '55000';
    END IF;
    RETURN NULL;
END
$$;
REVOKE ALL ON FUNCTION public.fn_enterprise_nonce_pg_write_guard() FROM PUBLIC;

CREATE TRIGGER trg_00_enterprise_nonce_pg_write_guard
    BEFORE INSERT OR UPDATE OR DELETE OR TRUNCATE ON public.enterprise_internal_request_nonce
    FOR EACH STATEMENT EXECUTE FUNCTION public.fn_enterprise_nonce_pg_write_guard();

-- Only the migration owner (or an explicitly authorized cutover operator)
-- can call this function. Once committed, it is safe to retry to resume import.
CREATE FUNCTION public.fn_fence_enterprise_nonce_pg()
RETURNS TABLE (epoch bigint, total bigint)
LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog
AS $$
DECLARE
    prior_epoch bigint;
    prior_total bigint;
    cutover_time timestamptz;
    cutover_epoch bigint;
    cutover_total bigint;
    importable boolean;
BEGIN
    IF current_setting('transaction_isolation') <> 'read committed' THEN
        RAISE EXCEPTION 'Enterprise nonce fencing requires READ COMMITTED' USING ERRCODE = '55000';
    END IF;
    -- Wait for pre-fence INSERT and cleanup transactions to commit or abort.
    LOCK TABLE public.enterprise_internal_request_nonce IN SHARE ROW EXCLUSIVE MODE;
    SELECT c.epoch, c.total INTO STRICT prior_epoch, prior_total
        FROM public.enterprise_nonce_wal_cutover AS c WHERE c.singleton FOR UPDATE;
    IF prior_epoch IS NOT NULL THEN
        RETURN QUERY SELECT prior_epoch, prior_total;
        RETURN;
    END IF;

    cutover_time := clock_timestamp();
    cutover_epoch := txid_current();
    -- Match the Ra enterprise nonce quota before irreversibly fencing PG.
    SELECT count(*), coalesce(bool_and(
        credential_domain IN ('application', 'integration_system')
        AND credential_id > 0 AND octet_length(nonce) BETWEEN 16 AND 128
        AND nonce COLLATE "C" ~ '^[A-Za-z0-9_-]+$'
        AND isfinite(expires_at) AND expires_at <= cutover_time + interval '601 seconds'
    ), true) INTO cutover_total, importable FROM (
        SELECT credential_domain, credential_id, nonce, expires_at
            FROM public.enterprise_internal_request_nonce
            WHERE expires_at >= cutover_time LIMIT 100001
    ) AS live_nonce;
    IF cutover_total > 100000 THEN
        RAISE EXCEPTION 'Active PG enterprise nonces exceed Journal import capacity' USING ERRCODE = '54000';
    END IF;
    IF NOT importable THEN
        RAISE EXCEPTION 'Active PG enterprise nonce cannot be imported into Journal' USING ERRCODE = '55000';
    END IF;
    UPDATE public.enterprise_nonce_wal_cutover AS c
        SET epoch = cutover_epoch, frozen_at = cutover_time, total = cutover_total WHERE c.singleton;
    RETURN QUERY SELECT cutover_epoch, cutover_total;
END
$$;
REVOKE ALL ON FUNCTION public.fn_fence_enterprise_nonce_pg() FROM PUBLIC;
