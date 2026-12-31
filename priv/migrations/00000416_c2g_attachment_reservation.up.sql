SET LOCAL lock_timeout = '5s';
SET LOCAL statement_timeout = '30s';
-- Immutable attachment identity remains unchanged (179/190). A legacy file
-- purpose has NULL anchor_msg_id; reserve its exact object/message association
-- separately before Ra acceptance. No message/recipient grant comes from this row.
CREATE TABLE public.c2g_attachment_reservation (
    attachment_id bigint PRIMARY KEY CHECK (attachment_id > 0),
    msg_id text NOT NULL UNIQUE CHECK (octet_length(msg_id) BETWEEN 1 AND 40),
    creator_user_id bigint NOT NULL CHECK (creator_user_id > 0),
    group_id bigint NOT NULL CHECK (group_id > 0),
    object_key text NOT NULL UNIQUE CHECK (octet_length(object_key) BETWEEN 1 AND 1024),
    request_hash text NOT NULL CHECK (request_hash ~ '^[a-f0-9]{64}$'),
    state text NOT NULL DEFAULT 'pending' CHECK (state IN ('pending','committed')),
    attempt_token text CHECK (attempt_token IS NULL OR octet_length(attempt_token)=32),
    attempt_until timestamptz,
    unknown_seen boolean NOT NULL DEFAULT false,
    conv_seq bigint CHECK (conv_seq > 0),
    created_at timestamptz NOT NULL DEFAULT clock_timestamp(),
    updated_at timestamptz NOT NULL DEFAULT clock_timestamp(),
    CHECK ((attempt_token IS NULL) = (attempt_until IS NULL)),
    CHECK ((state='committed') = (conv_seq IS NOT NULL)),
    CHECK (state <> 'committed' OR attempt_token IS NULL)
);
ALTER TABLE public.c2g_attachment_reservation OWNER TO v5_fn_owner;
REVOKE ALL ON public.c2g_attachment_reservation FROM PUBLIC;
GRANT SELECT (attachment_id,state) ON public.c2g_attachment_reservation TO v5_app_runtime;
-- Only the exact authoritative direct-winner and projected facts are readable
-- by the narrow attachment definer. Neither runtime nor definer gains writes.
-- Prior 415 ACL already contains object_key, attempt_state and target fields;
-- only proof columns are newly required (rollback preserves prior grants).
GRANT SELECT (proof_sha256,proof_size) ON public.attach_direct_attempt TO v5_fn_owner;
GRANT SELECT (msg_id,from_id,to_id,msg_type,payload,created_at,e2ee) ON public.msg_c2g TO v5_fn_owner;
GRANT SELECT (msg_id,from_id,to_gid,conv_seq,recipient_uids,created_at)
    ON public.msg_c2g_recipient_snapshot TO v5_fn_owner;
GRANT SELECT (msg_id,from_id,group_id,chat_type,conv_seq,msg_type,payload,created_at,e2ee)
    ON public.msg_store TO v5_fn_owner;


-- Independent row-local last line of defense: a legacy direct-delete worker
-- may have taken an old statement snapshot before the reservation committed.
-- Reserving uses the same attachment row lock; trigger rechecks the pending
-- relation on the new row version. Logical status/access revocation is untouched.
CREATE FUNCTION public.fn_c2g_attachment_pending_delete_guard() RETURNS trigger
LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog, pg_temp AS $$
BEGIN
    IF TG_OP = 'DELETE' THEN
        IF EXISTS (SELECT 1 FROM public.c2g_attachment_reservation r
                   WHERE r.attachment_id=OLD.id AND r.state='pending') THEN
            RAISE EXCEPTION 'pending group Journal attachment' USING ERRCODE='23510';
        END IF;
        RETURN OLD;
    END IF;
    IF NEW.group_file_id IS NOT NULL AND NEW.group_file_id IS DISTINCT FROM OLD.group_file_id
       AND EXISTS (SELECT 1 FROM public.c2g_attachment_reservation r WHERE r.attachment_id=OLD.id) THEN
        RAISE EXCEPTION 'group Journal attachment cannot become a group file' USING ERRCODE='23510';
    END IF;
    IF NEW.lifecycle_state IS DISTINCT FROM OLD.lifecycle_state
       AND EXISTS (SELECT 1 FROM public.c2g_attachment_reservation r
                   WHERE r.attachment_id=OLD.id AND r.state='pending') THEN
        RAISE EXCEPTION 'pending group Journal attachment' USING ERRCODE='23510';
    END IF;
    RETURN NEW;
END $$;
ALTER FUNCTION public.fn_c2g_attachment_pending_delete_guard() OWNER TO v5_fn_owner;
REVOKE ALL ON FUNCTION public.fn_c2g_attachment_pending_delete_guard() FROM PUBLIC;
CREATE TRIGGER trg_c2g_attachment_pending_delete_guard
BEFORE DELETE OR UPDATE OF lifecycle_state,group_file_id ON public.attachment
FOR EACH ROW EXECUTE FUNCTION public.fn_c2g_attachment_pending_delete_guard();

-- Album references use the same object lock, and cannot widen the visibility
-- of a message attachment before/after its exact conversation anchor.
CREATE FUNCTION public.fn_c2g_attachment_album_guard() RETURNS trigger
LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog, pg_temp AS $$
DECLARE v_id bigint;
BEGIN
    IF NEW.status=1 THEN
        PERFORM pg_catalog.pg_advisory_xact_lock(pg_catalog.hashtextextended(NEW.photo_url,168));
        SELECT id INTO v_id FROM public.attachment WHERE path=NEW.photo_url FOR UPDATE;
        IF EXISTS (SELECT 1 FROM public.c2g_attachment_reservation r WHERE r.attachment_id=v_id) THEN
            RAISE EXCEPTION 'group Journal attachment cannot become an album photo' USING ERRCODE='23510';
        END IF;
    END IF;
    RETURN NEW;
END $$;
ALTER FUNCTION public.fn_c2g_attachment_album_guard() OWNER TO v5_fn_owner;
REVOKE ALL ON FUNCTION public.fn_c2g_attachment_album_guard() FROM PUBLIC;
CREATE TRIGGER trg_c2g_attachment_album_guard
BEFORE INSERT OR UPDATE OF photo_url,status ON public.group_album_photo
FOR EACH ROW EXECUTE FUNCTION public.fn_c2g_attachment_album_guard();

-- Only these token/identity-bound SECURITY DEFINER routines may mutate the
-- reservation. They do not confer a message/recipient grant or visibility.
CREATE FUNCTION public.fn_c2g_attachment_claim(p_msg text,p_creator bigint,p_group bigint,
    p_key text,p_hash text,p_type text,p_size bigint,p_sha text,p_token text,p_lease_ms bigint)
RETURNS text LANGUAGE plpgsql SECURITY DEFINER SET search_path=pg_catalog,pg_temp AS $$
DECLARE v_a public.attachment%ROWTYPE; v_r public.c2g_attachment_reservation%ROWTYPE;
BEGIN
    IF p_type IS NULL OR p_token IS NULL OR p_hash IS NULL OR p_key IS NULL OR p_msg IS NULL
       OR p_creator IS NULL OR p_group IS NULL OR p_size IS NULL OR p_lease_ms IS NULL
       OR p_type NOT IN ('file','image') OR p_creator<=0 OR p_group<=0 OR p_size<=0
       OR p_lease_ms NOT BETWEEN 30000 AND 120000 OR p_token !~ '^[a-f0-9]{32}$'
       OR p_hash !~ '^[a-f0-9]{64}$' THEN RETURN 'denied'; END IF;
    IF NOT EXISTS (SELECT 1 FROM public.group_member gm JOIN public."group" g ON g.id=gm.group_id
                   WHERE gm.group_id=p_group AND gm.user_id=p_creator AND gm.status=1
                     AND g.status=1 AND g.e2ee_mode=0)
    THEN RETURN 'denied'; END IF;
    PERFORM pg_catalog.pg_advisory_xact_lock(pg_catalog.hashtextextended(p_key,168));
    SELECT a.* INTO v_a FROM public.attachment a WHERE a.path=p_key
      AND a.creator_user_id=p_creator AND a.scope='group' AND a.scope_ref=p_group::text
      AND a.size=p_size AND a.cipher IS NULL AND a.status=1 AND a.lifecycle_state='live'
      AND a.group_file_id IS NULL FOR UPDATE;
    IF NOT FOUND OR (v_a.anchor_msg_id IS DISTINCT FROM p_msg
        AND NOT (p_type='file' AND v_a.anchor_msg_id IS NULL))
       OR EXISTS(SELECT 1 FROM public.group_album_photo ga WHERE ga.photo_url=p_key AND ga.status=1)
    THEN RETURN 'denied'; END IF;
    IF NOT EXISTS (
        SELECT 1 FROM public.attach_pending p JOIN public.attach_direct_attempt w
            ON w.object_key=p.object_key AND w.attempt_state='WINNER'
        WHERE p.object_key=p_key AND p.confirmed_attachment_id=v_a.id
          AND p.creator_user_id=p_creator AND p.direct_state='CONFIRMED' AND p.session_state='confirmed'
          AND p.storage_driver=v_a.storage_driver AND p.storage_namespace=v_a.storage_namespace
          AND p.storage_container=v_a.storage_container AND p.storage_locator_sha256=v_a.storage_locator_sha256
          AND p.direct_expected->>'sha256'=v_a.file_hash256
          AND p.direct_expected->>'size_bytes'=v_a.size::text
          AND p.direct_expected->>'mime'=v_a.mime_type
          AND w.target_key=v_a.storage_physical_key AND w.target_driver=v_a.storage_driver
          AND w.target_namespace=v_a.storage_namespace AND w.target_container=v_a.storage_container
          AND w.proof_sha256=v_a.file_hash256 AND w.proof_size=v_a.size
          AND ((p_type='image' AND v_a.mime_type IN ('image/png','image/jpeg','image/webp','image/gif')
                AND (p_sha IS NULL OR v_a.file_hash256=p_sha)
                AND p.upload_registration->'declaration'->>'purpose'='message')
            OR (p_type='file' AND v_a.mime_type='application/octet-stream' AND v_a.file_hash256=p_sha
                AND ((p.upload_registration->'declaration'->>'purpose'='attachment'
                      AND v_a.anchor_msg_id IS NULL)
                  OR (p.upload_registration->'declaration'->>'purpose'='message'
                      AND v_a.anchor_msg_id=p_msg))))
    ) THEN RETURN 'denied'; END IF;
    IF v_a.anchor_conv_seq IS NULL THEN
        INSERT INTO public.c2g_attachment_reservation
            (attachment_id,msg_id,creator_user_id,group_id,object_key,request_hash,attempt_token,attempt_until)
        VALUES(v_a.id,p_msg,p_creator,p_group,p_key,p_hash,p_token,
               clock_timestamp()+(p_lease_ms*interval '1 millisecond'))
        ON CONFLICT DO NOTHING;
        IF FOUND THEN
            UPDATE public.attachment SET gc_verified=false WHERE id=v_a.id;
            RETURN 'claimed';
        END IF;
    END IF;
    SELECT * INTO v_r FROM public.c2g_attachment_reservation
        WHERE attachment_id=v_a.id AND msg_id=p_msg AND creator_user_id=p_creator
        AND group_id=p_group AND object_key=p_key AND request_hash=p_hash FOR UPDATE;
    IF NOT FOUND THEN RETURN 'denied'; END IF;
    IF v_r.state='committed' AND v_r.conv_seq=v_a.anchor_conv_seq THEN RETURN 'committed'; END IF;
    IF v_a.anchor_conv_seq IS NOT NULL OR v_r.state<>'pending' THEN RETURN 'denied'; END IF;
    UPDATE public.c2g_attachment_reservation SET unknown_seen=unknown_seen OR attempt_token IS NOT NULL,
        attempt_token=p_token,attempt_until=clock_timestamp()+(p_lease_ms*interval '1 millisecond'),
        updated_at=clock_timestamp()
        WHERE attachment_id=v_a.id AND state='pending'
        AND (attempt_token IS NULL OR attempt_until<=clock_timestamp());
    IF FOUND THEN RETURN 'claimed'; ELSE RETURN 'denied'; END IF;
END $$;
ALTER FUNCTION public.fn_c2g_attachment_claim(text,bigint,bigint,text,text,text,bigint,text,text,bigint) OWNER TO v5_fn_owner;
REVOKE ALL ON FUNCTION public.fn_c2g_attachment_claim(text,bigint,bigint,text,text,text,bigint,text,text,bigint) FROM PUBLIC;
GRANT EXECUTE ON FUNCTION public.fn_c2g_attachment_claim(text,bigint,bigint,text,text,text,bigint,text,text,bigint) TO v5_app_runtime;

CREATE FUNCTION public.fn_c2g_attachment_finish(p_msg text,p_token text,p_outcome text)
RETURNS boolean LANGUAGE plpgsql SECURITY DEFINER SET search_path=pg_catalog,pg_temp AS $$
BEGIN
    IF p_outcome IS NULL OR p_token IS NULL OR p_msg IS NULL
       OR p_outcome NOT IN ('definite_reject','uncertain') OR p_token !~ '^[a-f0-9]{32}$' THEN RETURN false; END IF;
    IF p_outcome='definite_reject' THEN
        DELETE FROM public.c2g_attachment_reservation WHERE msg_id=p_msg AND attempt_token=p_token
            AND state='pending' AND NOT unknown_seen;
        IF FOUND THEN RETURN true; END IF;
    END IF;
    UPDATE public.c2g_attachment_reservation SET unknown_seen=true,attempt_token=NULL,
        attempt_until=NULL,updated_at=clock_timestamp()
        WHERE msg_id=p_msg AND attempt_token=p_token AND state='pending';
    RETURN FOUND;
END $$;
ALTER FUNCTION public.fn_c2g_attachment_finish(text,text,text) OWNER TO v5_fn_owner;
REVOKE ALL ON FUNCTION public.fn_c2g_attachment_finish(text,text,text) FROM PUBLIC;
GRANT EXECUTE ON FUNCTION public.fn_c2g_attachment_finish(text,text,text) TO v5_app_runtime;

CREATE FUNCTION public.fn_c2g_attachment_project(p_msg text,p_creator bigint,p_group bigint,
    p_seq bigint,p_key text,p_hash text) RETURNS TABLE(attachment_id bigint,bound boolean)
LANGUAGE plpgsql SECURITY DEFINER SET search_path=pg_catalog,pg_temp AS $$
DECLARE v_a public.attachment%ROWTYPE; v_r public.c2g_attachment_reservation%ROWTYPE; v_live boolean;
BEGIN
    PERFORM pg_catalog.pg_advisory_xact_lock(pg_catalog.hashtextextended(p_key,168));
    SELECT a.* INTO v_a FROM public.attachment a WHERE a.path=p_key
      AND a.creator_user_id=p_creator AND a.scope='group' AND a.scope_ref=p_group::text FOR UPDATE;
    v_live := FOUND AND v_a.status=1 AND v_a.lifecycle_state='live';
    -- The actual Journal projection writes the archive, ordinary group row
    -- and frozen recipient snapshot in this same transaction first. A caller
    -- supplied seq/digest alone is not a materialized attachment fact.
    IF p_seq IS NULL OR p_seq<=0 OR NOT EXISTS (
        SELECT 1 FROM public.msg_c2g m
        JOIN public.msg_c2g_recipient_snapshot s
          ON s.msg_id=m.msg_id AND s.from_id=m.from_id AND s.to_gid=m.to_id
          AND s.created_at=m.created_at AND s.conv_seq=p_seq
        JOIN public.msg_store a
          ON a.msg_id=m.msg_id AND a.from_id=m.from_id AND a.group_id=m.to_id
          AND a.chat_type='c2g' AND a.conv_seq=p_seq AND a.msg_type=m.msg_type
          AND a.created_at=m.created_at AND a.e2ee IS NULL
        WHERE m.msg_id=p_msg AND m.from_id=p_creator AND m.to_id=p_group
          AND m.msg_type IN ('image','file') AND m.e2ee IS NULL
          AND cardinality(s.recipient_uids)>0
          AND m.payload->>'uri'=p_key AND a.payload::text::jsonb=m.payload
    ) THEN RAISE EXCEPTION 'unmaterialized group Journal attachment' USING ERRCODE='23510'; END IF;
    UPDATE public.c2g_attachment_reservation r SET state='committed',conv_seq=p_seq,
        attempt_token=NULL,attempt_until=NULL,unknown_seen=true,updated_at=clock_timestamp()
        WHERE r.msg_id=p_msg AND r.creator_user_id=p_creator AND r.group_id=p_group
          AND r.object_key=p_key AND r.request_hash=p_hash AND (r.conv_seq IS NULL OR r.conv_seq=p_seq)
        RETURNING r.* INTO v_r;
    IF NOT FOUND OR p_seq<=0 THEN RAISE EXCEPTION 'attachment reservation conflict' USING ERRCODE='23510'; END IF;
    attachment_id := v_r.attachment_id;
    bound := false;
    -- Revoked/purged reference still projects the durable message; never revive it.
    IF NOT v_live THEN RETURN NEXT; RETURN; END IF;
    IF v_a.id<>v_r.attachment_id OR v_a.group_file_id IS NOT NULL
       OR (v_a.anchor_msg_id IS NOT NULL AND v_a.anchor_msg_id<>p_msg)
       OR (v_a.anchor_conv_seq IS NOT NULL AND v_a.anchor_conv_seq<>p_seq)
    THEN RAISE EXCEPTION 'attachment anchor conflict' USING ERRCODE='23510'; END IF;
    IF v_a.anchor_conv_seq IS NULL THEN
        UPDATE public.attachment SET anchor_conv_seq=p_seq,updated_at=clock_timestamp()
            WHERE id=v_a.id AND anchor_conv_seq IS NULL;
        IF NOT FOUND THEN RAISE EXCEPTION 'attachment anchor race' USING ERRCODE='40001'; END IF;
        bound := true;
    END IF;
    RETURN NEXT;
END $$;
ALTER FUNCTION public.fn_c2g_attachment_project(text,bigint,bigint,bigint,text,text) OWNER TO v5_fn_owner;
REVOKE ALL ON FUNCTION public.fn_c2g_attachment_project(text,bigint,bigint,bigint,text,text) FROM PUBLIC;
GRANT EXECUTE ON FUNCTION public.fn_c2g_attachment_project(text,bigint,bigint,bigint,text,text) TO v5_app_runtime;

CREATE FUNCTION public.fn_c2g_attachment_pending_summary() RETURNS TABLE(
    pending_count bigint, unknown_count bigint, oldest_age_seconds bigint)
LANGUAGE sql STABLE SECURITY DEFINER SET search_path=pg_catalog,pg_temp AS $$
    SELECT count(*), count(*) FILTER (WHERE unknown_seen OR attempt_until<=now()),
           coalesce(extract(epoch FROM (now()-min(created_at)))::bigint,0)
    FROM public.c2g_attachment_reservation WHERE state='pending'
$$;
ALTER FUNCTION public.fn_c2g_attachment_pending_summary() OWNER TO v5_fn_owner;
REVOKE ALL ON FUNCTION public.fn_c2g_attachment_pending_summary() FROM PUBLIC;
GRANT EXECUTE ON FUNCTION public.fn_c2g_attachment_pending_summary() TO v5_app_runtime;

-- Do not relax immutable attachment identity or existing retention/GC guards.
-- The new pending reference participates in the authoritative locked intent.
CREATE OR REPLACE FUNCTION public.fn_v5_intent_ordinary_delete(p_path text, p_reason text)
RETURNS void LANGUAGE plpgsql SECURITY DEFINER SET search_path = public AS $$
DECLARE v_a attachment%ROWTYPE; v_p attach_pending%ROWTYPE; v_bucket text;
BEGIN
    PERFORM fn_v5_lock_ordinary_upload(p_path);
    SELECT * INTO v_a FROM attachment WHERE path = p_path FOR UPDATE;
    IF NOT FOUND THEN
        RAISE EXCEPTION 'v5 intent unknown attachment' USING ERRCODE = 'P0002';
    END IF;
    -- Eligibility conjunction, re-checked under lock; unknown => not eligible.
    IF v_a.lifecycle_state <> 'live' THEN
        RAISE EXCEPTION 'v5 intent non-live asset' USING ERRCODE = '23510';
    END IF;
    IF NOT v_a.gc_verified THEN
        RAISE EXCEPTION 'v5 intent requires proven reference-zero (gc_verified)'
            USING ERRCODE = '23510';
    END IF;
    IF fn_talk_record_war_blocks(v_a.id) THEN
        RAISE EXCEPTION 'v5 intent blocked by workspace retention'
            USING ERRCODE = '23510';
    END IF;
    IF EXISTS (SELECT 1 FROM enterprise_attachment_retention
               WHERE attachment_id = v_a.id
                 AND (hold_state = 'held'
                      OR purge_state IS DISTINCT FROM 'purged')) THEN
        RAISE EXCEPTION 'v5 intent blocked by EAR' USING ERRCODE = '23510';
    END IF;
    IF v_a.group_file_id IS NOT NULL
       AND EXISTS (SELECT 1 FROM group_file WHERE id = v_a.group_file_id) THEN
        RAISE EXCEPTION 'v5 intent blocked by live group_file binding'
            USING ERRCODE = '23510';
    END IF;
    -- T06（00000212）：talk_record 有效业务引用（含未到期 processing lease）
    -- 阻止普通域删除意图——pre-lock 快速拒绝。
    IF EXISTS (SELECT 1 FROM talk_record_attachment_ref trar
               WHERE trar.attachment_id = v_a.id
                 AND trar.state = 'bound'
                 AND (trar.lease_until IS NULL OR trar.lease_until > now())) THEN
        RAISE EXCEPTION 'v5 intent blocked by talk_record reference'
            USING ERRCODE = '23510';
    END IF;
    SELECT * INTO v_p FROM attach_pending WHERE object_key = p_path;
    IF FOUND AND (v_p.upload_expires_at IS NULL OR v_p.upload_expires_at > now()) THEN
        RAISE EXCEPTION 'v5 intent upload capability not exhausted'
            USING ERRCODE = '23510';
    END IF;
    IF EXISTS (SELECT 1 FROM attachment_object_deletion WHERE path = p_path) THEN
        RAISE EXCEPTION 'v5 intent job already exists (tombstone)'
            USING ERRCODE = '23505';
    END IF;
    -- Object lock ordering: identity lock, then queue path lock (seed 168).
    PERFORM fn_v5_lock_identity(v_a.storage_driver, v_a.storage_namespace,
                                v_a.storage_container, v_a.path);
    PERFORM pg_advisory_xact_lock(hashtextextended(v_a.path, 168));
    -- Cross-domain same-identity rejection.
    IF EXISTS (SELECT 1 FROM enterprise_asset_delete_queue q
               WHERE q.storage_namespace = v_a.storage_namespace
                 AND q.storage_container = v_a.storage_container
                 AND q.object_key = v_a.path) THEN
        RAISE EXCEPTION 'v5 intent cross-domain identity conflict'
            USING ERRCODE = '23510';
    END IF;
    -- W3-01：锁后资格复核（02 §4——取锁前的候选查询不构成授权）：
    -- 绑定事务与 intent 在同一对象锁上线性化，先提交者唯一胜出。
    IF v_a.group_file_id IS NOT NULL
       AND EXISTS (SELECT 1 FROM group_file gf WHERE gf.id = v_a.group_file_id) THEN
        RAISE EXCEPTION 'v5 intent blocked by live group_file binding'
            USING ERRCODE = '23510';
    END IF;
    IF EXISTS (SELECT 1 FROM user_collect uc
               WHERE uc.attach_file_hash256 <> '' AND v_a.file_hash256 = ANY(string_to_array(uc.attach_file_hash256, ','))
                 AND uc.status = 1) THEN
        RAISE EXCEPTION 'v5 intent blocked by collect reference'
            USING ERRCODE = '23510';
    END IF;
    IF EXISTS (SELECT 1 FROM public.group_album_photo gap
               WHERE gap.photo_url = v_a.path AND gap.status = 1) THEN
        RAISE EXCEPTION 'v5 intent blocked by group album reference'
            USING ERRCODE = '23510';
    END IF;
    IF public.fn_v5_channel_reference_blocks(v_a.path) THEN
        RAISE EXCEPTION 'v5 intent blocked by channel message reference'
            USING ERRCODE = '23510';
    END IF;
    IF public.fn_v5_moment_reference_blocks(v_a.path) THEN
        RAISE EXCEPTION 'v5 intent blocked by moment media reference'
            USING ERRCODE = '23510';
    END IF;
    -- T06（00000212）：锁后复核 talk_record 有效引用（gc_verified 为缓存标志，
    -- 绑定可能晚于上次 refresh —— 02 §5"intent 在对象锁内重查全部引用"）。
    IF EXISTS (SELECT 1 FROM talk_record_attachment_ref trar
               WHERE trar.attachment_id = v_a.id
                 AND trar.state = 'bound'
                 AND (trar.lease_until IS NULL OR trar.lease_until > now())) THEN
        RAISE EXCEPTION 'v5 intent blocked by talk_record reference'
            USING ERRCODE = '23510';
    END IF;
    IF EXISTS (SELECT 1 FROM public.c2g_attachment_reservation r
               WHERE r.attachment_id = v_a.id AND r.state = 'pending') THEN
        RAISE EXCEPTION 'v5 intent blocked by pending group Journal attachment'
            USING ERRCODE = '23510';
    END IF;
    UPDATE attachment SET lifecycle_state = 'delete_intent'
        WHERE id = v_a.id AND lifecycle_state = 'live';
    IF NOT FOUND THEN
        RAISE EXCEPTION 'v5 intent lost eligibility race' USING ERRCODE = '40001';
    END IF;
    INSERT INTO attachment_object_deletion
        (path, bucket, storage_driver, storage_namespace, storage_container,
         storage_locator_sha256, storage_physical_key, job_state, next_retry_at, last_error_code)
    VALUES (v_a.path, v_a.url, v_a.storage_driver, v_a.storage_namespace,
            v_a.storage_container, v_a.storage_locator_sha256, v_a.storage_physical_key,
            'ready', now(), NULL);
    INSERT INTO attachment_lifecycle_v5_audit
        (queue_domain, object_key, storage_namespace, action, reason, actor, details)
    VALUES ('ordinary', v_a.path, v_a.storage_namespace, 'delete_intent',
            p_reason, current_user,
            jsonb_build_object('attachment_id', v_a.id,
                               'locator', v_a.storage_locator_sha256));
END;
$$;
