-- Explicit operator fence for the shared enterprise idempotency namespace.
CREATE TABLE public.enterprise_receipt_wal_cutover (
    singleton boolean PRIMARY KEY CHECK (singleton),
    authority_id uuid NOT NULL DEFAULT gen_random_uuid(),
    epoch bigint CHECK (epoch > 0),
    frozen_at timestamptz,
    sealed_digest bytea CHECK (sealed_digest IS NULL OR (epoch IS NOT NULL AND octet_length(sealed_digest) = 32)),
    total bigint CHECK (total BETWEEN 0 AND 100000),
    CHECK ((epoch IS NULL AND frozen_at IS NULL AND total IS NULL)
        OR (epoch IS NOT NULL AND frozen_at IS NOT NULL AND total IS NOT NULL))
);
INSERT INTO public.enterprise_receipt_wal_cutover (singleton) VALUES (true);
REVOKE ALL ON TABLE public.enterprise_receipt_wal_cutover FROM PUBLIC;

CREATE TABLE public.enterprise_external_receipt_admission (
    transaction_id bigint PRIMARY KEY,
    epoch bigint NOT NULL CHECK (epoch > 0 AND transaction_id > epoch),
    primary_identity text NOT NULL CHECK (octet_length(primary_identity) BETWEEN 1 AND 128),
    generation bigint NOT NULL CHECK (generation > 0),
    organization_id bigint NOT NULL CHECK (organization_id > 0),
    source_kind text NOT NULL CHECK (source_kind IN ('application', 'integration_system')),
    source_id bigint NOT NULL CHECK (source_id > 0),
    idempotency_key text NOT NULL CHECK (idempotency_key COLLATE "C" ~ '^[ -~]{1,128}$'),
    request_digest text NOT NULL CHECK (request_digest COLLATE "C" ~ '^[0-9a-f]{64}$')
);
REVOKE ALL ON TABLE public.enterprise_external_receipt_admission FROM PUBLIC;

CREATE FUNCTION public.fn_enterprise_receipt_pg_write_guard()
RETURNS trigger
LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog
AS $$
DECLARE
    current_epoch bigint;
BEGIN
    SELECT epoch INTO STRICT current_epoch
        FROM public.enterprise_receipt_wal_cutover WHERE singleton FOR SHARE;
    IF current_epoch IS NULL THEN
        IF TG_OP = 'DELETE' THEN RETURN OLD; END IF;
        RETURN NEW;
    END IF;
    IF TG_OP IN ('DELETE', 'TRUNCATE') THEN
        RAISE EXCEPTION 'Enterprise PG receipt authority is fenced' USING ERRCODE = '55000';
    END IF;
    IF TG_OP = 'UPDATE' AND (
        (OLD.organization_id, OLD.source_kind, OLD.source_id, OLD.idempotency_key)
            IS DISTINCT FROM (NEW.organization_id, NEW.source_kind, NEW.source_id, NEW.idempotency_key)
        OR (OLD.resource_type IN ('enterprise_message', 'enterprise_channel_message')
            AND OLD.expires_at >= clock_timestamp())
    ) THEN
        RAISE EXCEPTION 'Enterprise PG receipt scope is fenced' USING ERRCODE = '55000';
    END IF;
    IF NEW.resource_type IN ('enterprise_message', 'enterprise_channel_message') OR NOT EXISTS (
        SELECT 1 FROM public.enterprise_external_receipt_admission AS a
        WHERE a.epoch = current_epoch AND a.transaction_id = txid_current_if_assigned()
          AND a.organization_id = NEW.organization_id AND a.source_kind = NEW.source_kind
          AND a.source_id = NEW.source_id AND a.idempotency_key = NEW.idempotency_key
          AND a.request_digest = NEW.request_digest
    ) THEN
        RAISE EXCEPTION 'Enterprise PG receipt write has no matching Ra admission' USING ERRCODE = '55000';
    END IF;
    RETURN NEW;
END
$$;
REVOKE ALL ON FUNCTION public.fn_enterprise_receipt_pg_write_guard() FROM PUBLIC;

CREATE TRIGGER trg_00_enterprise_receipt_pg_write_guard
    BEFORE INSERT OR UPDATE OR DELETE ON public.enterprise_internal_idempotency
    FOR EACH ROW EXECUTE FUNCTION public.fn_enterprise_receipt_pg_write_guard();
CREATE TRIGGER trg_00_enterprise_receipt_pg_truncate_guard
    BEFORE TRUNCATE ON public.enterprise_internal_idempotency
    FOR EACH STATEMENT EXECUTE FUNCTION public.fn_enterprise_receipt_pg_write_guard();

CREATE FUNCTION public.fn_fence_enterprise_receipt_pg()
RETURNS TABLE (epoch bigint, total bigint)
LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog
AS $$
DECLARE
    cutoff timestamptz;
    snapshot_count bigint;
    importable boolean;
    prior_epoch bigint;
    prior_total bigint;
BEGIN
    IF current_setting('transaction_isolation') <> 'read committed' THEN
        RAISE EXCEPTION 'Enterprise receipt fencing requires READ COMMITTED' USING ERRCODE = '55000';
    END IF;
    LOCK TABLE public.enterprise_internal_idempotency IN SHARE ROW EXCLUSIVE MODE;
    SELECT c.epoch, c.total INTO STRICT prior_epoch, prior_total
        FROM public.enterprise_receipt_wal_cutover c WHERE singleton FOR UPDATE;
    IF prior_epoch IS NOT NULL THEN
        RETURN QUERY SELECT prior_epoch, prior_total;
        RETURN;
    END IF;
    cutoff := clock_timestamp();
    SELECT count(*), coalesce(bool_and(
        organization_id > 0 AND source_id > 0
        AND source_kind IN ('application', 'integration_system')
        AND idempotency_key COLLATE "C" ~ '^[ -~]{1,128}$'
        AND request_digest COLLATE "C" ~ '^[0-9a-f]{64}$'
        AND isfinite(expires_at)
        AND CASE WHEN resource_type IN ('enterprise_message', 'enterprise_channel_message') THEN
            coalesce(response_code BETWEEN 200 AND 299
                AND octet_length(response_body) BETWEEN 1 AND 4096
                AND (resource_id IS NULL OR resource_id > 0), false)
            ELSE true END
    ), true) INTO snapshot_count, importable
    FROM (
        SELECT * FROM public.enterprise_internal_idempotency
        WHERE expires_at >= cutoff LIMIT 100001
    ) AS live_rows;
    IF snapshot_count > 100000 THEN
        RAISE EXCEPTION 'Active PG receipts exceed Journal import capacity' USING ERRCODE = '54000';
    END IF;
    IF NOT importable THEN
        RAISE EXCEPTION 'Active PG receipt cannot be imported into Journal' USING ERRCODE = '55000';
    END IF;
    prior_epoch := txid_current();
    UPDATE public.enterprise_receipt_wal_cutover AS c
        SET epoch = prior_epoch, frozen_at = cutoff, total = snapshot_count WHERE c.singleton;
    RETURN QUERY SELECT prior_epoch, snapshot_count;
END
$$;
REVOKE ALL ON FUNCTION public.fn_fence_enterprise_receipt_pg() FROM PUBLIC;

CREATE FUNCTION public.fn_enterprise_receipt_snapshot_state()
RETURNS TABLE (epoch bigint, total bigint, sealed_digest bytea)
LANGUAGE sql SECURITY DEFINER SET search_path = pg_catalog
AS $$
    SELECT c.epoch, c.total, c.sealed_digest
        FROM public.enterprise_receipt_wal_cutover AS c
        WHERE c.singleton AND NOT pg_is_in_recovery()
          AND (c.epoch IS NULL OR c.epoch IS DISTINCT FROM txid_current_if_assigned())
$$;
REVOKE ALL ON FUNCTION public.fn_enterprise_receipt_snapshot_state() FROM PUBLIC;
GRANT EXECUTE ON FUNCTION public.fn_enterprise_receipt_snapshot_state() TO v5_app_runtime;

-- Ordered PG keyset scan. The importer sorts converted hashes globally before Ra import.
CREATE FUNCTION public.fn_enterprise_receipt_snapshot_page(
    expected_epoch bigint, after_org bigint, after_kind text, after_source bigint, after_key text, page_size integer)
RETURNS TABLE (organization_id bigint, source_kind text, source_id bigint, idempotency_key text,
    request_digest text, resource_type text, resource_id bigint, response_code integer, response_body text,
    expires_at_ms bigint)
LANGUAGE sql SECURITY DEFINER SET search_path = pg_catalog
AS $$
    SELECT r.organization_id, r.source_kind::text, r.source_id, r.idempotency_key,
        r.request_digest, r.resource_type,
        CASE WHEN r.resource_type IN ('enterprise_message', 'enterprise_channel_message') THEN r.resource_id END,
        CASE WHEN r.resource_type IN ('enterprise_message', 'enterprise_channel_message') THEN r.response_code END,
        CASE WHEN r.resource_type IN ('enterprise_message', 'enterprise_channel_message') THEN r.response_body END,
        floor(extract(epoch FROM r.expires_at) * 1000)::bigint
    FROM public.enterprise_receipt_wal_cutover AS c
    CROSS JOIN public.enterprise_internal_idempotency AS r
    WHERE c.singleton AND NOT pg_is_in_recovery()
      AND c.epoch = expected_epoch AND c.epoch IS DISTINCT FROM txid_current_if_assigned()
      AND c.sealed_digest IS NULL AND r.expires_at >= c.frozen_at AND page_size BETWEEN 1 AND 128
      AND (r.organization_id, r.source_kind COLLATE "C", r.source_id, r.idempotency_key COLLATE "C")
        > (after_org, after_kind COLLATE "C", after_source, after_key COLLATE "C")
    ORDER BY r.organization_id, r.source_kind COLLATE "C", r.source_id, r.idempotency_key COLLATE "C"
    LIMIT least(greatest(page_size, 0), 128)
$$;
REVOKE ALL ON FUNCTION public.fn_enterprise_receipt_snapshot_page(bigint,bigint,text,bigint,text,integer) FROM PUBLIC;


-- Called by the snapshot operator after reading the matching ready receipt
-- digest from Ra. Once sealed, the PG page API is permanently closed.
CREATE FUNCTION public.fn_seal_enterprise_receipt_snapshot(
    expected_epoch bigint, expected_total bigint, ready_digest bytea)
RETURNS boolean
LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog
AS $$
DECLARE
    prior_digest bytea;
BEGIN
    IF pg_is_in_recovery() OR ready_digest IS NULL OR octet_length(ready_digest) <> 32 THEN
        RETURN false;
    END IF;
    SELECT c.sealed_digest INTO prior_digest FROM public.enterprise_receipt_wal_cutover c
    WHERE c.singleton AND c.epoch = expected_epoch AND c.total = expected_total
      AND c.epoch IS DISTINCT FROM txid_current_if_assigned() FOR UPDATE;
    IF NOT FOUND THEN RETURN false; END IF;
    IF prior_digest IS NOT NULL THEN RETURN prior_digest = ready_digest; END IF;
    UPDATE public.enterprise_receipt_wal_cutover SET sealed_digest = ready_digest WHERE singleton;
    RETURN true;
END
$$;
REVOKE ALL ON FUNCTION public.fn_seal_enterprise_receipt_snapshot(bigint,bigint,bytea) FROM PUBLIC;

-- Bind a transaction lookup to the same physical primary history and the
-- same database authority. Timeline changes require explicit reconciliation.
CREATE FUNCTION public.fn_enterprise_receipt_primary_identity(expected_epoch bigint)
RETURNS text
LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog
AS $$
DECLARE
    identity text;
BEGIN
    IF pg_is_in_recovery() OR expected_epoch IS NULL OR expected_epoch <= 0 THEN
        RETURN NULL;
    END IF;
    SELECT concat(c.authority_id, ':', (pg_control_system()).system_identifier, ':',
        d.oid, ':', left(pg_walfile_name(pg_current_wal_insert_lsn()), 8))
        INTO identity
    FROM public.enterprise_receipt_wal_cutover c
    JOIN pg_database d ON d.datname = current_database()
    WHERE c.singleton AND c.epoch = expected_epoch AND c.epoch IS DISTINCT FROM txid_current_if_assigned();
    RETURN identity;
END
$$;
REVOKE ALL ON FUNCTION public.fn_enterprise_receipt_primary_identity(bigint) FROM PUBLIC;

CREATE FUNCTION public.fn_enterprise_receipt_transaction_state(
    expected_epoch bigint, expected_primary text, transaction_id bigint)
RETURNS text
LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog
AS $$
DECLARE
    observed_primary text;
BEGIN
    observed_primary := public.fn_enterprise_receipt_primary_identity(expected_epoch);
    IF observed_primary IS NULL OR observed_primary IS DISTINCT FROM expected_primary
        OR transaction_id IS NULL OR transaction_id <= expected_epoch THEN
        RETURN NULL;
    END IF;
    -- NULL is unresolvable, never evidence of rollback.
    RETURN pg_xact_status(transaction_id::text::xid8);
END
$$;
REVOKE ALL ON FUNCTION public.fn_enterprise_receipt_transaction_state(bigint,text,bigint) FROM PUBLIC;

-- Compact durable PG outcome. The original response stays in the PG receipt
-- table. Retain this evidence until Ra settlement is acknowledged.
CREATE TABLE public.enterprise_external_receipt_outcome (
    epoch bigint NOT NULL CHECK (epoch > 0),
    primary_identity text NOT NULL CHECK (octet_length(primary_identity) BETWEEN 1 AND 128),
    generation bigint NOT NULL CHECK (generation > 0),
    transaction_id bigint NOT NULL CHECK (transaction_id > epoch),
    organization_id bigint NOT NULL CHECK (organization_id > 0),
    source_kind text NOT NULL CHECK (source_kind IN ('application', 'integration_system')),
    source_id bigint NOT NULL CHECK (source_id > 0),
    idempotency_key text NOT NULL CHECK (idempotency_key COLLATE "C" ~ '^[ -~]{1,128}$'),
    request_digest text NOT NULL CHECK (request_digest COLLATE "C" ~ '^[0-9a-f]{64}$'),
    expires_at_ms bigint NOT NULL CHECK (expires_at_ms > 0),
    PRIMARY KEY (epoch, primary_identity, generation, transaction_id)
);
REVOKE ALL ON TABLE public.enterprise_external_receipt_outcome FROM PUBLIC;

CREATE FUNCTION public.fn_record_external_enterprise_receipt_outcome(
    expected_epoch bigint, expected_primary text, generation bigint, transaction_id bigint,
    org bigint, domain text, source bigint, request_key text, digest text)
RETURNS boolean
LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog
AS $$
DECLARE
    observed_primary text;
    expiry bigint;
BEGIN
    observed_primary := public.fn_enterprise_receipt_primary_identity(expected_epoch);
    IF observed_primary IS NULL OR observed_primary IS DISTINCT FROM expected_primary
        OR transaction_id IS DISTINCT FROM txid_current_if_assigned() OR transaction_id <= expected_epoch THEN
        RETURN false;
    END IF;
    -- Require the completed row to have been written in this top-level
    -- transaction. A prior completed row cannot prove this claim committed.
    SELECT floor(extract(epoch FROM r.expires_at) * 1000)::bigint INTO expiry
    FROM public.enterprise_internal_idempotency r
    WHERE r.organization_id = org AND r.source_kind = domain AND r.source_id = source
      AND r.idempotency_key = request_key AND r.request_digest = digest
      AND r.resource_type NOT IN ('enterprise_message', 'enterprise_channel_message')
      AND r.response_code BETWEEN 200 AND 299 AND r.response_body IS NOT NULL
      AND r.xmin::text::bigint = mod(transaction_id, 4294967296::bigint)
      AND isfinite(r.expires_at);
    IF expiry IS NULL THEN
        RETURN false;
    END IF;
    INSERT INTO public.enterprise_external_receipt_outcome VALUES
        (expected_epoch, expected_primary, generation, transaction_id, org, domain, source, request_key, digest, expiry)
    ON CONFLICT DO NOTHING;
    RETURN EXISTS (
        SELECT 1 FROM public.enterprise_external_receipt_outcome AS o
        WHERE o.epoch = expected_epoch AND o.primary_identity = expected_primary
          AND o.generation = fn_record_external_enterprise_receipt_outcome.generation
          AND o.transaction_id = fn_record_external_enterprise_receipt_outcome.transaction_id
          AND o.organization_id = org AND o.source_kind = domain AND o.source_id = source
          AND o.idempotency_key = request_key AND o.request_digest = digest AND o.expires_at_ms = expiry
    );
END
$$;
REVOKE ALL ON FUNCTION public.fn_record_external_enterprise_receipt_outcome(
    bigint,text,bigint,bigint,bigint,text,bigint,text,text) FROM PUBLIC;

CREATE FUNCTION public.fn_external_enterprise_receipt_committed_expiry(
    expected_epoch bigint, expected_primary text, generation bigint, transaction_id bigint,
    org bigint, domain text, source bigint, request_key text, digest text)
RETURNS bigint
LANGUAGE sql SECURITY DEFINER SET search_path = pg_catalog
AS $$
    SELECT o.expires_at_ms FROM public.enterprise_external_receipt_outcome AS o
    WHERE o.epoch = expected_epoch AND o.primary_identity = expected_primary
      AND o.generation = $3 AND o.transaction_id = $4
      AND o.organization_id = org AND o.source_kind = domain AND o.source_id = source
      AND o.idempotency_key = request_key AND o.request_digest = digest
      AND o.transaction_id IS DISTINCT FROM txid_current_if_assigned()
      AND o.primary_identity = public.fn_enterprise_receipt_primary_identity(expected_epoch)
$$;
REVOKE ALL ON FUNCTION public.fn_external_enterprise_receipt_committed_expiry(
    bigint,text,bigint,bigint,bigint,text,bigint,text,text) FROM PUBLIC;


-- Only the trusted backend bridge may be granted EXECUTE. The bridge checks
-- Ra ownership before making this call; a GUC or ordinary SQL writer cannot
-- authorize its own transaction.
CREATE FUNCTION public.fn_admit_external_enterprise_receipt_tx(
    expected_epoch bigint, expected_primary text, generation bigint, transaction_id bigint,
    org bigint, domain text, source bigint, request_key text, digest text)
RETURNS boolean
LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog
AS $$
BEGIN
    IF public.fn_enterprise_receipt_primary_identity(expected_epoch) IS DISTINCT FROM expected_primary
        OR expected_primary IS NULL OR transaction_id IS NULL
        OR transaction_id IS DISTINCT FROM txid_current_if_assigned() OR transaction_id <= expected_epoch
        OR NOT EXISTS (SELECT 1 FROM public.enterprise_receipt_wal_cutover
            WHERE singleton AND epoch = expected_epoch AND sealed_digest IS NOT NULL) THEN
        RETURN false;
    END IF;
    INSERT INTO public.enterprise_external_receipt_admission VALUES
        (transaction_id, expected_epoch, expected_primary, generation, org, domain, source, request_key, digest)
    ON CONFLICT DO NOTHING;
    RETURN EXISTS (
        SELECT 1 FROM public.enterprise_external_receipt_admission a
        WHERE a.transaction_id = fn_admit_external_enterprise_receipt_tx.transaction_id
          AND a.epoch = expected_epoch AND a.primary_identity = expected_primary
          AND a.generation = fn_admit_external_enterprise_receipt_tx.generation
          AND a.organization_id = org AND a.source_kind = domain AND a.source_id = source
          AND a.idempotency_key = request_key AND a.request_digest = digest
    );
END
$$;
REVOKE ALL ON FUNCTION public.fn_admit_external_enterprise_receipt_tx(
    bigint,text,bigint,bigint,bigint,text,bigint,text,text) FROM PUBLIC;

CREATE FUNCTION public.fn_complete_external_enterprise_receipt_admission()
RETURNS trigger
LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog
AS $$
BEGIN
    IF NOT public.fn_record_external_enterprise_receipt_outcome(
        NEW.epoch, NEW.primary_identity, NEW.generation, NEW.transaction_id,
        NEW.organization_id, NEW.source_kind, NEW.source_id, NEW.idempotency_key, NEW.request_digest
    ) THEN
        RAISE EXCEPTION 'Enterprise PG admission did not produce a completed receipt' USING ERRCODE = '55000';
    END IF;
    DELETE FROM public.enterprise_external_receipt_admission AS a WHERE a.transaction_id = NEW.transaction_id;
    RETURN NULL;
END
$$;
REVOKE ALL ON FUNCTION public.fn_complete_external_enterprise_receipt_admission() FROM PUBLIC;

CREATE CONSTRAINT TRIGGER trg_complete_external_enterprise_receipt_admission
    AFTER INSERT ON public.enterprise_external_receipt_admission
    DEFERRABLE INITIALLY DEFERRED FOR EACH ROW EXECUTE FUNCTION public.fn_complete_external_enterprise_receipt_admission();
