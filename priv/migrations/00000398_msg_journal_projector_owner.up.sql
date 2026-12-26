-- The trusted handoff coordinator alone may register K. It must verify the
-- Journal freeze/install barriers before freeze/activate respectively.
-- No automatic enrollment, expiry takeover, or fallback after enrollment.
-- The provisioner pins one storage lineage per key. Restores and adoption of
-- existing nonzero checkpoints require a separate audited reconciliation.
CREATE TABLE public.msg_journal_projector_scope (
    consumer_id text NOT NULL CHECK (octet_length(consumer_id) BETWEEN 1 AND 256),
    partition_key text NOT NULL CHECK (octet_length(partition_key) BETWEEN 1 AND 256),
    deployment text NOT NULL CHECK (octet_length(deployment) BETWEEN 1 AND 128),
    tenant text NOT NULL CHECK (octet_length(tenant) BETWEEN 1 AND 128),
    lineage text NOT NULL CHECK (octet_length(lineage) BETWEEN 1 AND 128),
    PRIMARY KEY (consumer_id,partition_key)
);
ALTER TABLE public.msg_journal_projector_scope OWNER TO v5_fn_owner;
REVOKE ALL ON public.msg_journal_projector_scope FROM PUBLIC, v5_app_runtime, imboy_journal_role_projector;

CREATE TABLE public.msg_journal_projector_owner (
    consumer_id text NOT NULL,
    partition_key text NOT NULL,
    instance_id text NOT NULL CHECK (instance_id <> ''),
    epoch bigint NOT NULL CHECK (epoch > 0),
    handoff_id text NOT NULL CHECK (handoff_id <> ''),
    phase text NOT NULL CHECK (phase IN ('HANDOFF','ACTIVE','FROZEN')),
    lease_until timestamptz,
    renewal_xid xid8,
    prior_deadline timestamptz,
    CHECK ((renewal_xid IS NULL) = (prior_deadline IS NULL)),
    CHECK (prior_deadline IS NULL OR (phase='ACTIVE' AND prior_deadline<lease_until)),
    capability_hash bytea NOT NULL UNIQUE,
    admitted_xid xid8,
    target_seq bigint,
    admitted_event_id text,
    FOREIGN KEY (consumer_id,partition_key)
        REFERENCES public.msg_journal_projector_scope(consumer_id,partition_key),
    CHECK ((admitted_xid IS NULL) = (admitted_event_id IS NULL)),
    PRIMARY KEY (consumer_id,partition_key),
    FOREIGN KEY (consumer_id,partition_key)
        REFERENCES public.msg_journal_projector_checkpoint(consumer_id,partition_key),
    CHECK ((phase = 'ACTIVE') = (lease_until IS NOT NULL)),
    CHECK ((admitted_xid IS NULL) = (target_seq IS NULL))
);
ALTER TABLE public.msg_journal_projector_owner OWNER TO v5_fn_owner;
REVOKE ALL ON public.msg_journal_projector_owner FROM PUBLIC, v5_app_runtime;

-- D is a transaction receipt. It is never supplied by the projector and
-- never used to grant admission. No role below can update an existing receipt.
CREATE TABLE public.msg_journal_projector_decision (
    protocol integer NOT NULL CHECK (protocol=2),
    deployment text NOT NULL,
    tenant text NOT NULL,
    lineage text NOT NULL,
    consumer_id text NOT NULL,
    partition_key text NOT NULL,
    instance_id text NOT NULL,
    epoch bigint NOT NULL CHECK (epoch>0),
    handoff_id text NOT NULL,
    from_seq bigint NOT NULL CHECK (from_seq>=0),
    through_seq bigint NOT NULL CHECK (through_seq=from_seq+1),
    event_id text NOT NULL CHECK (octet_length(event_id) BETWEEN 1 AND 1024),
    decision_id uuid NOT NULL DEFAULT gen_random_uuid() UNIQUE,
    commit_xid xid8 NOT NULL DEFAULT pg_current_xact_id(),
    PRIMARY KEY (consumer_id,partition_key,through_seq),
    UNIQUE (consumer_id,partition_key,event_id),
    FOREIGN KEY (consumer_id,partition_key)
        REFERENCES public.msg_journal_projector_owner(consumer_id,partition_key)
);
ALTER TABLE public.msg_journal_projector_decision OWNER TO v5_fn_owner;
REVOKE ALL ON public.msg_journal_projector_decision FROM PUBLIC, v5_app_runtime, imboy_journal_role_projector;

CREATE FUNCTION public.fn_msg_journal_decision_immutable() RETURNS trigger
LANGUAGE plpgsql SET search_path = pg_catalog, pg_temp AS $$
BEGIN
    RAISE EXCEPTION 'immutable_projection_authority' USING ERRCODE='55000';
END
$$;
ALTER FUNCTION public.fn_msg_journal_decision_immutable() OWNER TO v5_fn_owner;
REVOKE ALL ON FUNCTION public.fn_msg_journal_decision_immutable() FROM PUBLIC;
CREATE TRIGGER trg_msg_journal_scope_immutable BEFORE UPDATE OR DELETE OR TRUNCATE
    ON public.msg_journal_projector_scope FOR EACH STATEMENT
    EXECUTE FUNCTION public.fn_msg_journal_decision_immutable();
CREATE TRIGGER trg_msg_journal_decision_immutable BEFORE UPDATE OR DELETE OR TRUNCATE
    ON public.msg_journal_projector_decision FOR EACH STATEMENT
    EXECUTE FUNCTION public.fn_msg_journal_decision_immutable();

-- Follow migration 349 provisioning. No login membership is granted here.
DO $$
BEGIN
    IF NOT EXISTS (SELECT 1 FROM pg_roles WHERE rolname='imboy_journal_decision_reader') THEN
        CREATE ROLE imboy_journal_decision_reader NOLOGIN NOSUPERUSER NOCREATEDB NOCREATEROLE NOREPLICATION NOBYPASSRLS;
    END IF;
    IF NOT EXISTS (SELECT 1 FROM pg_roles WHERE rolname='imboy_journal_decision_coordinator') THEN
        CREATE ROLE imboy_journal_decision_coordinator NOLOGIN NOSUPERUSER NOCREATEDB NOCREATEROLE NOREPLICATION NOBYPASSRLS;
    END IF;
    IF EXISTS (SELECT FROM pg_roles r
        WHERE rolname IN ('imboy_journal_decision_reader','imboy_journal_decision_coordinator')
          AND (rolcanlogin OR rolsuper OR rolcreatedb OR rolcreaterole OR rolreplication OR rolbypassrls
               OR EXISTS (SELECT FROM pg_auth_members m WHERE m.member=r.oid)))
    THEN RAISE EXCEPTION 'unsafe_decision_role' USING ERRCODE='55000'; END IF;
    IF EXISTS (SELECT FROM pg_roles r WHERE NOT r.rolsuper
        AND (pg_has_role(r.oid,'imboy_journal_decision_coordinator','MEMBER')
             OR pg_has_role(r.oid,'imboy_journal_decision_reader','MEMBER'))
        AND (pg_has_role(r.oid,'v5_app_runtime','MEMBER')
             OR pg_has_role(r.oid,'imboy_journal_role_projector','MEMBER')
             OR pg_has_role(r.oid,'v5_fn_owner','MEMBER')
             OR (pg_has_role(r.oid,'imboy_journal_decision_coordinator','MEMBER')
                 AND pg_has_role(r.oid,'imboy_journal_decision_reader','MEMBER'))))
    THEN RAISE EXCEPTION 'overlapping_decision_roles' USING ERRCODE='55000'; END IF;
END
$$;
-- Strip default grants on the new objects before granting individual reads.
REVOKE ALL ON public.msg_journal_projector_decision, public.msg_journal_projector_scope,
    public.msg_journal_projector_owner FROM imboy_journal_decision_reader,
    imboy_journal_decision_coordinator, imboy_journal_role_projector, v5_app_runtime, PUBLIC;
GRANT SELECT ON public.msg_journal_projector_scope TO imboy_journal_decision_coordinator;
GRANT SELECT ON public.msg_journal_projector_decision, public.msg_journal_projector_scope,
    public.msg_journal_projector_checkpoint TO imboy_journal_decision_reader;
GRANT SELECT (consumer_id,partition_key,phase,epoch,handoff_id,instance_id)
    ON public.msg_journal_projector_owner TO imboy_journal_decision_reader;

-- A deferred trigger can be flushed early. An extension is usable only
-- after its own transaction committed strictly before the previous cutoff.
CREATE FUNCTION public.fn_msg_journal_lease_live(o public.msg_journal_projector_owner)
RETURNS boolean LANGUAGE plpgsql STABLE SET search_path = pg_catalog, pg_temp AS $$
DECLARE
    distance numeric;
BEGIN
    IF o.phase IS DISTINCT FROM 'ACTIVE' OR o.lease_until<=clock_timestamp() THEN RETURN false; END IF;
    IF o.renewal_xid IS NULL THEN RETURN true; END IF;
    IF current_setting('track_commit_timestamp') <> 'on' THEN RETURN false; END IF;
    -- Never interpret a recycled 32-bit XID as the original commit.
    distance := pg_snapshot_xmax(pg_current_snapshot())::text::numeric - o.renewal_xid::text::numeric;
    IF distance NOT BETWEEN 1 AND 2147483647 THEN RETURN false; END IF;
    RETURN coalesce(pg_xact_commit_timestamp(o.renewal_xid::xid) < o.prior_deadline,false);
END
$$;
ALTER FUNCTION public.fn_msg_journal_lease_live(public.msg_journal_projector_owner) OWNER TO v5_fn_owner;
REVOKE ALL ON FUNCTION public.fn_msg_journal_lease_live(public.msg_journal_projector_owner) FROM PUBLIC;

CREATE FUNCTION public.fn_msg_journal_reader_live(c text,k text)
RETURNS boolean LANGUAGE sql STABLE SECURITY DEFINER SET search_path = pg_catalog, pg_temp AS $$
    SELECT public.fn_msg_journal_lease_live(o) FROM public.msg_journal_projector_owner o
    WHERE consumer_id=c AND partition_key=k AND NOT pg_is_in_recovery()
$$;
ALTER FUNCTION public.fn_msg_journal_reader_live(text,text) OWNER TO v5_fn_owner;
REVOKE ALL ON FUNCTION public.fn_msg_journal_reader_live(text,text) FROM PUBLIC, v5_app_runtime;
GRANT EXECUTE ON FUNCTION public.fn_msg_journal_reader_live(text,text) TO imboy_journal_decision_reader;

-- Expose only a live cutoff in the reader's statement snapshot. Never grant raw lease columns.
CREATE FUNCTION public.fn_msg_journal_reader_deadline(c text,k text)
RETURNS bigint LANGUAGE sql STABLE SECURITY DEFINER SET search_path = pg_catalog, pg_temp AS $$
    SELECT floor(extract(epoch FROM o.lease_until)*1000)::bigint
    FROM public.msg_journal_projector_owner o
    WHERE o.consumer_id=c AND o.partition_key=k AND NOT pg_is_in_recovery()
      AND public.fn_msg_journal_lease_live(o)
$$;
ALTER FUNCTION public.fn_msg_journal_reader_deadline(text,text) OWNER TO v5_fn_owner;
REVOKE ALL ON FUNCTION public.fn_msg_journal_reader_deadline(text,text) FROM PUBLIC, v5_app_runtime;
GRANT EXECUTE ON FUNCTION public.fn_msg_journal_reader_deadline(text,text) TO imboy_journal_decision_reader;

-- Every operation locks the checkpoint before the owner. The first registration
-- writes a new tuple version so an older repeatable-read writer must restart.
CREATE FUNCTION public.fn_msg_journal_owner_transition(
    c text, k text, action text, instance text, expected_epoch bigint,
    handoff text, ttl_ms integer, capability text
) RETURNS bigint LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog, pg_temp AS $$
DECLARE
    o public.msg_journal_projector_owner%ROWTYPE;
    digest bytea := sha256(convert_to(capability,'UTF8'));
    prefix_seq bigint;
    deadline timestamptz;
    checked_at timestamptz;
BEGIN
    IF coalesce(octet_length(capability),0) < 32 OR coalesce(octet_length(instance),0) NOT BETWEEN 1 AND 128
        OR coalesce(octet_length(handoff),0) NOT BETWEEN 1 AND 128 OR expected_epoch IS NULL OR action IS NULL THEN
        RAISE EXCEPTION 'owner_identity_required' USING ERRCODE='55000';
    END IF;
    -- Match the Journal ownership domain before creating any checkpoint.
    IF action='reserve' AND (coalesce(octet_length(c),0) NOT BETWEEN 1 AND 256 OR coalesce(octet_length(k),0) NOT BETWEEN 1 AND 256
        OR starts_with(k,'rtc:')) THEN
        RAISE EXCEPTION 'owner_partition_unsupported' USING ERRCODE='55000';
    END IF;
    -- The legacy act: writer can commit side effects on another connection.
    IF action='reserve' AND starts_with(k,'act:') THEN
        RAISE EXCEPTION 'owner_nontransactional_partition' USING ERRCODE='55000';
    END IF;
    IF action='reserve' AND expected_epoch=0 THEN
        INSERT INTO public.msg_journal_projector_checkpoint(consumer_id,partition_key)
            VALUES (c,k) ON CONFLICT DO NOTHING;
    END IF;
    SELECT last_partition_seq INTO prefix_seq FROM public.msg_journal_projector_checkpoint
        WHERE consumer_id=c AND partition_key=k FOR UPDATE;
    IF NOT FOUND THEN RAISE EXCEPTION 'checkpoint_missing' USING ERRCODE='55000'; END IF;
    SELECT * INTO o FROM public.msg_journal_projector_owner
        WHERE consumer_id=c AND partition_key=k FOR UPDATE;
    IF NOT FOUND THEN
        IF action <> 'reserve' OR expected_epoch <> 0 THEN
            RAISE EXCEPTION 'owner_missing' USING ERRCODE='55000';
        END IF;
        IF prefix_seq<>0 OR NOT EXISTS (SELECT FROM public.msg_journal_projector_scope
            WHERE consumer_id=c AND partition_key=k) THEN
            RAISE EXCEPTION 'owner_bootstrap_required' USING ERRCODE='55000';
        END IF;
        UPDATE public.msg_journal_projector_checkpoint SET last_partition_seq=last_partition_seq
            WHERE consumer_id=c AND partition_key=k;
        INSERT INTO public.msg_journal_projector_owner
            (consumer_id,partition_key,instance_id,epoch,handoff_id,phase,capability_hash)
            VALUES (c,k,instance,1,handoff,'HANDOFF',digest);
        RETURN 1;
    END IF;
    IF o.admitted_xid=pg_current_xact_id() THEN
        RAISE EXCEPTION 'owner_transaction_open' USING ERRCODE='55000';
    END IF;
    IF action='reserve' AND o.phase='FROZEN' AND o.epoch=expected_epoch
        AND o.handoff_id<>handoff AND o.capability_hash<>digest THEN
        UPDATE public.msg_journal_projector_owner
            SET epoch=o.epoch+1, instance_id=instance, handoff_id=handoff,
                phase='HANDOFF', capability_hash=digest, admitted_xid=NULL, target_seq=NULL, admitted_event_id=NULL
            WHERE consumer_id=c AND partition_key=k;
        RETURN o.epoch+1;
    END IF;
    IF o.instance_id<>instance OR o.handoff_id<>handoff OR o.capability_hash<>digest THEN
        RAISE EXCEPTION 'owner_mismatch' USING ERRCODE='55000';
    END IF;
    IF action='reserve' AND o.phase='HANDOFF' AND o.epoch-1=expected_epoch THEN
        RETURN o.epoch;
    END IF;
    IF o.epoch<>expected_epoch THEN RAISE EXCEPTION 'epoch_mismatch' USING ERRCODE='55000'; END IF;
    checked_at := clock_timestamp();
    IF action='freeze' THEN
        UPDATE public.msg_journal_projector_owner SET phase='FROZEN', lease_until=NULL, renewal_xid=NULL, prior_deadline=NULL
            WHERE consumer_id=c AND partition_key=k;
    ELSIF action='activate' AND public.fn_msg_journal_lease_live(o) THEN
        RETURN o.epoch;
    ELSIF action='renew' AND ttl_ms BETWEEN 1 AND 3600000
        AND current_setting('track_commit_timestamp')='on' AND public.fn_msg_journal_lease_live(o) THEN
        deadline := checked_at + ttl_ms * interval '1 millisecond';
        IF deadline<=o.lease_until THEN
            RAISE EXCEPTION 'owner_extension_required' USING ERRCODE='55000';
        END IF;
        UPDATE public.msg_journal_projector_owner
            SET prior_deadline=o.lease_until, lease_until=deadline, renewal_xid=pg_current_xact_id()
            WHERE consumer_id=c AND partition_key=k;
    ELSIF action='activate' AND o.phase='HANDOFF' AND ttl_ms BETWEEN 1 AND 3600000 THEN
        deadline := checked_at + ttl_ms * interval '1 millisecond';
        UPDATE public.msg_journal_projector_owner SET phase='ACTIVE', lease_until=deadline
            WHERE consumer_id=c AND partition_key=k;
    ELSE
        RAISE EXCEPTION 'invalid_owner_transition' USING ERRCODE='55000';
    END IF;
    RETURN o.epoch;
END
$$;
ALTER FUNCTION public.fn_msg_journal_owner_transition(text,text,text,text,bigint,text,integer,text)
    OWNER TO v5_fn_owner;
REVOKE ALL ON FUNCTION public.fn_msg_journal_owner_transition(text,text,text,text,bigint,text,integer,text)
    FROM PUBLIC, v5_app_runtime, imboy_journal_role_projector, imboy_journal_decision_reader;
GRANT EXECUTE ON FUNCTION public.fn_msg_journal_owner_transition(text,text,text,text,bigint,text,integer,text)
    TO imboy_journal_decision_coordinator;

-- Transaction-scoped admission uses a protected xid8, never a caller-set GUC.
-- The coordinator supplies a fresh high-entropy per-K capability over a
-- protected channel. No plaintext token is stored in the owner table.
CREATE FUNCTION public.fn_msg_journal_owner_admit(
    c text, k text, instance text, generation bigint, handoff text,
    expected_p bigint, target_p bigint, capability text, event_id text,
    deployment text, tenant text, lineage text
) RETURNS bigint LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog, pg_temp AS $$
DECLARE
    p bigint;
BEGIN
    IF coalesce(octet_length(event_id),0) NOT BETWEEN 1 AND 1024 THEN
        RAISE EXCEPTION 'owner_event_required' USING ERRCODE='55000';
    END IF;
    SELECT last_partition_seq INTO p FROM public.msg_journal_projector_checkpoint
        WHERE consumer_id=c AND partition_key=k FOR UPDATE;
    IF NOT FOUND OR expected_p IS DISTINCT FROM p OR target_p IS DISTINCT FROM p+1 THEN
        RAISE EXCEPTION 'invalid_owner_prefix' USING ERRCODE='55000';
    END IF;
    -- The checkpoint lock serializes admission and handoff. Scope is append-only.
    IF NOT EXISTS (SELECT FROM public.msg_journal_projector_scope s
        WHERE s.consumer_id=c AND s.partition_key=k AND s.deployment=$10
            AND s.tenant=$11 AND s.lineage=$12) THEN
        RAISE EXCEPTION 'owner_scope_mismatch' USING ERRCODE='55000';
    END IF;
    UPDATE public.msg_journal_projector_owner AS current_owner SET admitted_xid=pg_current_xact_id(),
        target_seq=target_p, admitted_event_id=event_id
        WHERE consumer_id=c AND partition_key=k AND phase='ACTIVE' AND instance_id=instance
            AND epoch=generation AND handoff_id=handoff AND public.fn_msg_journal_lease_live(current_owner)
            AND capability_hash=sha256(convert_to(capability,'UTF8'))
            AND admitted_xid IS DISTINCT FROM pg_current_xact_id();
    IF NOT FOUND THEN RAISE EXCEPTION 'owner_admission_denied' USING ERRCODE='55000'; END IF;
    RETURN p;
END
$$;
ALTER FUNCTION public.fn_msg_journal_owner_admit(text,text,text,bigint,text,bigint,bigint,text,text,text,text,text)
    OWNER TO v5_fn_owner;
REVOKE ALL ON FUNCTION public.fn_msg_journal_owner_admit(text,text,text,bigint,text,bigint,bigint,text,text,text,text,text)
    FROM PUBLIC, imboy_journal_decision_reader, imboy_journal_decision_coordinator;
GRANT EXECUTE ON FUNCTION public.fn_msg_journal_owner_admit(text,text,text,bigint,text,bigint,bigint,text,text,text,text,text)
    TO v5_app_runtime, imboy_journal_role_projector;

CREATE FUNCTION public.fn_msg_journal_owner_guard() RETURNS trigger
LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog, pg_temp AS $$
DECLARE
    o public.msg_journal_projector_owner%ROWTYPE;
BEGIN
    IF (OLD.consumer_id,OLD.partition_key) IS DISTINCT FROM (NEW.consumer_id,NEW.partition_key) THEN
        RAISE EXCEPTION 'immutable_projector_key' USING ERRCODE='55000';
    END IF;
    SELECT * INTO o FROM public.msg_journal_projector_owner
        WHERE consumer_id=OLD.consumer_id AND partition_key=OLD.partition_key FOR UPDATE;
    IF FOUND AND (NOT public.fn_msg_journal_lease_live(o)
            OR o.admitted_xid IS DISTINCT FROM pg_current_xact_id()
            OR NEW.last_partition_seq IS DISTINCT FROM o.target_seq
            OR NEW.last_partition_seq<>OLD.last_partition_seq+1) THEN
        RAISE EXCEPTION 'owner_fence_rejected' USING ERRCODE='55000';
    END IF;
    IF FOUND THEN
        INSERT INTO public.msg_journal_projector_decision
            (protocol,deployment,tenant,lineage,consumer_id,partition_key,
             instance_id,epoch,handoff_id,from_seq,through_seq,event_id)
        SELECT 2,s.deployment,s.tenant,s.lineage,s.consumer_id,s.partition_key,
               o.instance_id,o.epoch,o.handoff_id,OLD.last_partition_seq,NEW.last_partition_seq,
               o.admitted_event_id
          FROM public.msg_journal_projector_scope s
         WHERE s.consumer_id=o.consumer_id AND s.partition_key=o.partition_key;
        IF NOT FOUND THEN RAISE EXCEPTION 'owner_scope_missing' USING ERRCODE='55000'; END IF;
    END IF;
    RETURN NEW;
END
$$;
ALTER FUNCTION public.fn_msg_journal_owner_guard() OWNER TO v5_fn_owner;
REVOKE ALL ON FUNCTION public.fn_msg_journal_owner_guard() FROM PUBLIC;
CREATE TRIGGER trg_msg_journal_owner_guard BEFORE UPDATE ON public.msg_journal_projector_checkpoint
    FOR EACH ROW EXECUTE FUNCTION public.fn_msg_journal_owner_guard();

-- Admitting a batch without committing its exact checkpoint rolls it back.
-- Immediate constraints at admission fail closed. Even if explicitly flushed
-- after the write, the row lock excludes a successor until transaction end.
CREATE FUNCTION public.fn_msg_journal_owner_commit() RETURNS trigger
LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog, pg_temp AS $$
BEGIN
    -- The commit timestamp remains mandatory even after an early trigger flush.
    IF NEW.lease_until IS DISTINCT FROM OLD.lease_until THEN
        IF least(OLD.lease_until, NEW.lease_until) <= clock_timestamp() THEN
            RAISE EXCEPTION 'owner_lease_commit_denied' USING ERRCODE='55000';
        END IF;
        RETURN NULL;
    END IF;
    PERFORM 1 FROM public.msg_journal_projector_checkpoint p
        JOIN public.msg_journal_projector_decision d USING (consumer_id,partition_key)
        WHERE p.consumer_id=NEW.consumer_id AND p.partition_key=NEW.partition_key
            AND p.last_partition_seq=NEW.target_seq AND d.through_seq=NEW.target_seq
            AND d.commit_xid=NEW.admitted_xid AND d.event_id=NEW.admitted_event_id;
    IF NOT FOUND OR NEW.lease_until<=clock_timestamp() THEN
        RAISE EXCEPTION 'owner_commit_denied' USING ERRCODE='55000';
    END IF;
    RETURN NULL;
END
$$;
ALTER FUNCTION public.fn_msg_journal_owner_commit() OWNER TO v5_fn_owner;
REVOKE ALL ON FUNCTION public.fn_msg_journal_owner_commit() FROM PUBLIC;
CREATE CONSTRAINT TRIGGER trg_msg_journal_owner_commit AFTER UPDATE ON public.msg_journal_projector_owner
    DEFERRABLE INITIALLY DEFERRED FOR EACH ROW
    WHEN ((NEW.admitted_xid IS NOT NULL AND NEW.admitted_xid IS DISTINCT FROM OLD.admitted_xid)
       OR (NEW.lease_until IS NOT NULL AND NEW.lease_until IS DISTINCT FROM OLD.lease_until))
    EXECUTE FUNCTION public.fn_msg_journal_owner_commit();

-- Read only. A primary-side observation is never an authorization to advance
-- Ra. In particular, an ACTIVE observation can expire in transit.
CREATE FUNCTION public.fn_msg_journal_owner_status(c text, k text)
RETURNS TABLE(phase text, committed_p bigint, generation bigint, lease_valid boolean)
LANGUAGE sql VOLATILE SECURITY DEFINER SET search_path = pg_catalog, pg_temp AS $$
    SELECT COALESCE(o.phase, 'UNREGISTERED'), COALESCE(p.last_partition_seq, 0::bigint),
           COALESCE(o.epoch, 0::bigint),
           public.fn_msg_journal_lease_live(o)
      FROM (SELECT c AS consumer_id, k AS partition_key) requested
      LEFT JOIN public.msg_journal_projector_checkpoint p USING (consumer_id,partition_key)
      LEFT JOIN public.msg_journal_projector_owner o USING (consumer_id,partition_key)
     WHERE NOT pg_is_in_recovery() AND c <> '' AND k <> ''
       AND (o.admitted_xid IS NULL OR o.admitted_xid IS DISTINCT FROM pg_current_xact_id_if_assigned())
$$;
ALTER FUNCTION public.fn_msg_journal_owner_status(text,text) OWNER TO v5_fn_owner;
REVOKE ALL ON FUNCTION public.fn_msg_journal_owner_status(text,text)
    FROM PUBLIC, imboy_journal_decision_reader, imboy_journal_decision_coordinator;
GRANT EXECUTE ON FUNCTION public.fn_msg_journal_owner_status(text,text)
    TO v5_app_runtime, imboy_journal_role_projector;

-- Migration 314 owns the pre-existing checkpoint ACL. Never silently revoke
-- unrelated grants there. Reject an unsafe installation instead.
DO $$
BEGIN
    IF EXISTS (SELECT FROM pg_roles WHERE rolname IN
        ('imboy_journal_decision_reader','imboy_journal_decision_coordinator')
        AND (has_table_privilege(oid,'public.msg_journal_projector_checkpoint','DELETE,TRUNCATE,TRIGGER')
            OR has_any_column_privilege(oid,'public.msg_journal_projector_checkpoint','INSERT,UPDATE')))
       OR has_any_column_privilege('imboy_journal_decision_coordinator',
            'public.msg_journal_projector_checkpoint','SELECT')
    THEN RAISE EXCEPTION 'unsafe_checkpoint_grants' USING ERRCODE='55000'; END IF;
END
$$;
