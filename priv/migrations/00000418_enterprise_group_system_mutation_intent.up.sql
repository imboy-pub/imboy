-- 418 reserved for typed OA membership intent. No existing migration or
-- generic group_member fence is changed.
-- Durable scope-bound pending OA workspace-group mutation. Tokens are generated
-- once by the authenticated coordinator, never from caller-supplied group owner.
CREATE TABLE public.enterprise_group_system_mutation_intent (
    operation_id bytea PRIMARY KEY CHECK (octet_length(operation_id)=16),
    organization_id bigint NOT NULL REFERENCES public.organization(id) ON DELETE RESTRICT,
    source_id bigint NOT NULL REFERENCES public.enterprise_integration_system(id) ON DELETE RESTRICT,
    credential_id bigint NOT NULL CHECK (credential_id>0),
    credential_revision bigint NOT NULL CHECK (credential_revision>0),
    binding_revision_key varchar(256) NOT NULL CHECK (length(binding_revision_key) BETWEEN 1 AND 256),
    idempotency_key varchar(128) NOT NULL CHECK (length(idempotency_key) BETWEEN 1 AND 128),
    request_digest bytea NOT NULL CHECK (octet_length(request_digest)=32),
    group_id bigint NOT NULL REFERENCES public.msg_journal_c2g_cutover(group_id) ON DELETE RESTRICT,
    cutover_epoch bigint NOT NULL CHECK (cutover_epoch>0),
    workspace_id bigint NOT NULL REFERENCES public.workspace(id) ON DELETE RESTRICT,
    tenant varchar(128) NOT NULL CHECK (octet_length(tenant) BETWEEN 1 AND 128),
    mutation_kind varchar(8) NOT NULL CHECK (mutation_kind IN ('add','remove','roles')),
    owner_uid bigint NOT NULL CHECK (owner_uid>0),
    normalized_input jsonb NOT NULL CHECK (jsonb_typeof(normalized_input)='object'),
    target_expectation jsonb NOT NULL CHECK (jsonb_typeof(target_expectation)='array'
        AND jsonb_array_length(target_expectation) BETWEEN 1 AND 200),
    entitlement_digest bytea NOT NULL CHECK (octet_length(entitlement_digest)=32),
    entitlement_revisions jsonb NOT NULL CHECK (jsonb_typeof(entitlement_revisions)='array'
        AND jsonb_array_length(entitlement_revisions) BETWEEN 1 AND 610),
    parent_token varchar(128) NOT NULL CHECK (length(parent_token) BETWEEN 1 AND 128),
    parent_revision bigint CHECK (parent_revision>0),
    state varchar(12) NOT NULL DEFAULT 'reserved'
        CHECK (state IN ('reserved','held','decided','projected','published','completed','rejected')),
    decision varchar(12) CHECK (decision IN ('committed','rejected')),
    receipt_digest bytea CHECK (octet_length(receipt_digest)=32),
    receipt_bytes bytea CHECK (octet_length(receipt_bytes) BETWEEN 1 AND 1048576),
    projection_summary jsonb CHECK (jsonb_typeof(projection_summary)='object'),
    response_digest bytea CHECK (octet_length(response_digest)=32),
    completed_at timestamptz,
    settled_at timestamptz,
    created_at timestamptz NOT NULL DEFAULT clock_timestamp(),
    updated_at timestamptz NOT NULL DEFAULT clock_timestamp(),
    CHECK ((state='reserved')=(parent_revision IS NULL)),
    CHECK ((state IN ('reserved','held'))=(decision IS NULL)),
    CHECK ((decision IS NULL)=(receipt_digest IS NULL)),
    CHECK ((decision IS NULL)=(receipt_bytes IS NULL)),
    CHECK (state<>'projected' OR decision='committed'),
    CHECK (state<>'completed' OR (decision='committed' AND response_digest IS NOT NULL)),
    CHECK (state<>'rejected' OR decision='rejected'),
    CHECK ((state IN ('completed','rejected'))=(completed_at IS NOT NULL)),
    CHECK (settled_at IS NULL OR completed_at IS NOT NULL)
);
ALTER TABLE public.enterprise_group_system_mutation_intent OWNER TO v5_fn_owner;
REVOKE ALL ON public.enterprise_group_system_mutation_intent FROM PUBLIC;
GRANT SELECT, INSERT ON public.enterprise_group_system_mutation_intent TO v5_app_runtime;
GRANT UPDATE(parent_revision,state,decision,receipt_digest,receipt_bytes,projection_summary,response_digest,
    completed_at,settled_at,updated_at) ON public.enterprise_group_system_mutation_intent TO v5_app_runtime;

-- One outstanding operation per exact group epoch; idempotency key cannot
-- be reclaimed while pending, even if ordinary HTTP receipt TTL expires.
CREATE UNIQUE INDEX uq_egsm_group_pending
    ON public.enterprise_group_system_mutation_intent(group_id,cutover_epoch)
    WHERE settled_at IS NULL;
CREATE UNIQUE INDEX uq_egsm_key_pending
    ON public.enterprise_group_system_mutation_intent(organization_id,source_id,idempotency_key)
    WHERE settled_at IS NULL;
CREATE INDEX i_egsm_recovery ON public.enterprise_group_system_mutation_intent(created_at,operation_id)
    WHERE settled_at IS NULL;

-- Exact target interlock for a pending operation, not a substitute for
-- current typed Journal credential/mapping/entitlement revisions. Canonical
-- target mutations must check this reservation in their existing lock order,
-- or use an equivalent ordered revision fence. No direct group_member grant.
CREATE TABLE public.enterprise_group_system_mutation_target (
    operation_id bytea NOT NULL REFERENCES public.enterprise_group_system_mutation_intent(operation_id) ON DELETE RESTRICT,
    user_id bigint NOT NULL CHECK (user_id>0),
    PRIMARY KEY(operation_id,user_id)
);
ALTER TABLE public.enterprise_group_system_mutation_target OWNER TO v5_fn_owner;
REVOKE ALL ON public.enterprise_group_system_mutation_target FROM PUBLIC;
GRANT SELECT, INSERT ON public.enterprise_group_system_mutation_target TO v5_app_runtime;
CREATE INDEX i_egsm_target_user ON public.enterprise_group_system_mutation_target(user_id,operation_id);

-- STAGED ADDENDUM TO 418; actual PG verification pending.
-- Existing dedicated role has checkpoint privilege; no direct role/owner UPDATE.
-- Trusted role projector validates typed Journal codec before calling these functions.
-- No grants to generic runtime of member mutation functions.

-- Function-owner privileges only (NOLOGIN role); runtime and dedicated
-- projector login never receive direct table writes. Exact narrow history/
-- workspace fields needed by the typed definer functions.
GRANT SELECT(id), UPDATE(id) ON public.organization TO v5_fn_owner;
GRANT SELECT(workspace_id,user_id,status),
    INSERT(workspace_id,user_id,role,status,joined_at,created_at,updated_at)
    ON public.workspace_member TO v5_fn_owner;
GRANT SELECT(group_id,user_id,generation_no,start_seq,end_seq),
    INSERT(group_id,user_id,generation_no,start_seq),
    UPDATE(end_seq,close_reason,updated_at) ON public.group_member_generation TO v5_fn_owner;
GRANT USAGE ON SEQUENCE public.group_member_generation_id_seq TO v5_fn_owner;
-- Existing refresh definer is granted to runtime only; this exact function-owner chain requires EXECUTE.
GRANT EXECUTE ON FUNCTION public.fn_msg_journal_c2g_refresh_member_count(bigint) TO v5_fn_owner;

-- Exact scope snapshot for shared Journal revision guard. The after-commit
-- reconciler runs on normal runtime connection, so only this read-only narrowly
-- bound function is granted to both roles. The actual revision guard runs
-- before projection, never a GUC-only substitute.
CREATE FUNCTION public.fn_egsm_workspace_revision_snapshot(op bytea, uid bigint)
RETURNS bytea LANGUAGE plpgsql SECURITY DEFINER STRICT
SET search_path=pg_catalog,public AS $$
DECLARE ws bigint;
BEGIN
    SELECT i.workspace_id INTO ws FROM public.enterprise_group_system_mutation_intent i
    JOIN public.enterprise_group_system_mutation_target t USING(operation_id)
    WHERE i.operation_id=op AND t.user_id=uid AND i.mutation_kind='add'
      AND (i.normalized_input->'backfill') @> to_jsonb(ARRAY[uid]);
    IF NOT FOUND THEN RETURN NULL; END IF;
    IF EXISTS (SELECT 1 FROM public.workspace_member w
        WHERE w.workspace_id=ws AND w.user_id=uid AND w.status='active') THEN
        RETURN decode('01','hex');
    END IF;
    RETURN decode('00','hex');
END $$;
ALTER FUNCTION public.fn_egsm_workspace_revision_snapshot(bytea,bigint) OWNER TO v5_fn_owner;
REVOKE ALL ON FUNCTION public.fn_egsm_workspace_revision_snapshot(bytea,bigint) FROM PUBLIC;
GRANT EXECUTE ON FUNCTION public.fn_egsm_workspace_revision_snapshot(bytea,bigint)
    TO imboy_journal_role_projector, v5_app_runtime;

-- The actual role-only worker locks scope and exact pending operation, then
-- receives only the reserved backfill targets. Existing parent hold and receipt
-- remain authoritative. Subsequent apply is in SAME PG transaction/checkpoint.
CREATE FUNCTION public.fn_egsm_lock_projection(op bytea, dg bytea, bytes bytea,
    grp bigint, epoch bigint, org bigint, ws bigint, src bigint,
    parent_rev bigint, parent_token_digest bytea,
    cred bigint, cred_rev bigint, binding_key text, req_digest bytea, ent_digest bytea, tenant_name text, op_kind text)
RETURNS jsonb LANGUAGE plpgsql SECURITY DEFINER STRICT
SET search_path=pg_catalog,public SET lock_timeout='3s' AS $$
DECLARE i public.enterprise_group_system_mutation_intent%ROWTYPE;
BEGIN
    -- Root/target locks are acquired in established order; NOWAIT means a
    -- contending canonical writer wins/retries rather than deadlocking.
    PERFORM id FROM public.organization WHERE id=org FOR SHARE NOWAIT;
    IF NOT FOUND THEN RETURN NULL; END IF;
    PERFORM id FROM public.workspace WHERE id=ws AND organization_id=org FOR UPDATE NOWAIT;
    IF NOT FOUND THEN RETURN NULL; END IF;
    -- The committed exact workspace group parent reservation serializes this
    -- operation. A channel bind must acquire the group lock in its existing
    -- control fence. Plain channel read below avoids granting broad table DML.
    PERFORM g.id FROM public."group" g JOIN public.msg_journal_c2g_cutover c ON c.group_id=g.id
      WHERE g.id=grp AND g.workspace_id=ws AND g.scope='workspace'
        AND g.status=1 AND c.cutover_epoch=epoch FOR UPDATE OF g NOWAIT;
    IF NOT FOUND OR EXISTS(SELECT 1 FROM public.channel WHERE discussion_group_id=grp) THEN RETURN NULL; END IF;
    SELECT x.* INTO i FROM public.enterprise_group_system_mutation_intent x
      WHERE x.operation_id=op AND x.group_id=grp AND x.cutover_epoch=epoch
        AND x.organization_id=org AND x.workspace_id=ws AND x.source_id=src
        AND x.parent_revision=parent_rev AND x.credential_id=cred AND x.credential_revision=cred_rev
        AND x.binding_revision_key=binding_key AND x.request_digest=req_digest
        AND x.entitlement_digest=ent_digest AND x.tenant=tenant_name AND x.mutation_kind=op_kind
      FOR UPDATE NOWAIT;
    IF NOT FOUND OR NOT EXISTS(SELECT 1 FROM public."group" gg WHERE gg.id=grp AND gg.owner_uid=i.owner_uid) OR sha256(convert_to(i.parent_token,'UTF8'))<>parent_token_digest THEN RETURN NULL; END IF;
    -- Already durably projected: exact replay only, no new effects.
    IF i.state IN ('projected','published','completed') AND i.decision='committed'
      AND i.receipt_digest=dg AND i.receipt_bytes=bytes THEN
        RETURN jsonb_build_object('replay',true,'backfill','[]'::jsonb);
    END IF;
    IF NOT EXISTS (SELECT 1 FROM public.msg_journal_c2g_parent_authority_intent p
       WHERE p.group_id=grp AND p.cutover_epoch=epoch AND p.revision=parent_rev
         AND p.token=i.parent_token AND p.tenant=i.tenant AND p.state='held') THEN RETURN NULL; END IF;
    IF i.state='held' THEN
        UPDATE public.enterprise_group_system_mutation_intent SET state='decided',
          decision='committed',receipt_digest=dg,receipt_bytes=bytes,updated_at=clock_timestamp()
          WHERE operation_id=op;
    ELSIF i.state<>'decided' OR i.decision<>'committed' OR i.receipt_digest<>dg
       OR i.receipt_bytes<>bytes THEN RETURN NULL;
    END IF;
    -- Do not require original credential still current after a committed J
    -- effect. Canonically ordered subsequent revocation must follow; current
    -- projection writes are bound to the immutable committed receipt.
    RETURN jsonb_build_object('replay',false,'backfill',COALESCE(i.normalized_input->'backfill','[]'::jsonb));
END $$;
ALTER FUNCTION public.fn_egsm_lock_projection(bytea,bytea,bytea,bigint,bigint,bigint,bigint,bigint,bigint,bytea,bigint,bigint,text,bytea,bytea,text,text)
  OWNER TO v5_fn_owner;
REVOKE ALL ON FUNCTION public.fn_egsm_lock_projection(bytea,bytea,bytea,bigint,bigint,bigint,bigint,bigint,bigint,bytea,bigint,bigint,text,bytea,bytea,text,text)
  FROM PUBLIC;
GRANT EXECUTE ON FUNCTION public.fn_egsm_lock_projection(bytea,bytea,bytea,bigint,bigint,bigint,bigint,bigint,bigint,bytea,bigint,bigint,text,bytea,bytea,text,text)
  TO imboy_journal_role_projector;

-- Narrow sequence capability required by existing journal_revision_repo:next_tx.
-- No direct group_member role, owner, target, or receipt modification grants.
GRANT USAGE ON SEQUENCE public.channel_admin_notice_revision_seq TO imboy_journal_role_projector;

-- Exact worker-only backfill; the caller must have prepared canonical
-- workspace-member revision under existing Journal guard in this same txn.
-- Revision guard's durable Ra command and after-commit reconciliation are NOT
-- optional. GUC merely carries same authorized row context for existing trigger.
CREATE FUNCTION public.fn_egsm_backfill_projection(op bytea,dg bytea, uid bigint, rev bigint)
RETURNS boolean LANGUAGE plpgsql SECURITY DEFINER STRICT
SET search_path=pg_catalog,public SET lock_timeout='3s' AS $$
DECLARE i public.enterprise_group_system_mutation_intent%ROWTYPE;
BEGIN
    IF rev<=0 THEN RETURN false; END IF;
    SELECT x.* INTO i FROM public.enterprise_group_system_mutation_intent x
     JOIN public.enterprise_group_system_mutation_target t USING(operation_id)
     WHERE x.operation_id=op AND x.receipt_digest=dg AND x.state='decided'
       AND x.decision='committed' AND x.mutation_kind='add' AND t.user_id=uid
       AND (x.normalized_input->'backfill') @> to_jsonb(ARRAY[uid])
     FOR UPDATE OF x;
    IF NOT FOUND THEN RETURN false; END IF;
    -- Reservation promised a missing row; never restore a removed member.
    IF EXISTS (SELECT 1 FROM public.workspace_member WHERE workspace_id=i.workspace_id AND user_id=uid)
      THEN RETURN false; END IF;
    PERFORM set_config('imboy.workspace_member_revision',i.workspace_id::text||':'||uid::text,true);
    INSERT INTO public.workspace_member(workspace_id,user_id,role,status,joined_at,created_at,updated_at)
      VALUES(i.workspace_id,uid,'member','active',clock_timestamp(),clock_timestamp(),clock_timestamp());
    RETURN true;
END $$;
ALTER FUNCTION public.fn_egsm_backfill_projection(bytea,bytea,bigint,bigint) OWNER TO v5_fn_owner;
REVOKE ALL ON FUNCTION public.fn_egsm_backfill_projection(bytea,bytea,bigint,bigint) FROM PUBLIC;
GRANT EXECUTE ON FUNCTION public.fn_egsm_backfill_projection(bytea,bytea,bigint,bigint) TO imboy_journal_role_projector;
-- Required v5_fn_owner table column privileges must be audited precisely before
-- combining into migration418. Never self-grant to generic runtime role.

-- Effect vector is produced only from the canonical decoded committed event;
-- JSON is a SQL parameter projection, not an alternate authority or HTTP input.
-- This role-only function is called in the SAME transaction as lock/prepare/
-- backfill and ordered checkpoint. Every effect checks previous projected state.
CREATE FUNCTION public.fn_egsm_apply_projection(op bytea, dg bytea, effects jsonb, jpos bigint)
RETURNS boolean LANGUAGE plpgsql SECURITY DEFINER STRICT
SET search_path=pg_catalog,public SET lock_timeout='3s'
SET imboy.projecting_group_role='on' AS $$
DECLARE
    i public.enterprise_group_system_mutation_intent%ROWTYPE;
    e jsonb; expected_target jsonb; prev jsonb; next_state jsonb; actual jsonb;
    kind text; u bigint; r bigint; j bigint; old_rank integer; old_status integer;
    ord integer:=0; seq bigint; seq_prev bigint:=0; event text; member_id bigint;
    bound bigint; changed boolean; new_rank integer; target_count integer;
BEGIN
    SELECT x.* INTO i FROM public.enterprise_group_system_mutation_intent x
     WHERE x.operation_id=op AND x.receipt_digest=dg AND x.decision='committed' FOR UPDATE OF x;
    IF NOT FOUND THEN RETURN false; END IF;
    IF i.state IN ('projected','published','completed') THEN RETURN true; END IF;
    IF i.state<>'decided' OR jsonb_typeof(effects)<>'array'
      OR jsonb_array_length(effects)<>jsonb_array_length(i.normalized_input->'targets')
      OR jpos<0 THEN RETURN false; END IF;
    SELECT c.pg_high_water_seq+jpos INTO bound FROM public.msg_journal_c2g_cutover c
     WHERE c.group_id=i.group_id AND c.cutover_epoch=i.cutover_epoch;
    IF NOT FOUND THEN RETURN false; END IF;
    FOR e IN SELECT value FROM jsonb_array_elements(effects) LOOP
        ord:=ord+1;
        IF (e->>'ordinal')::integer<>ord THEN RAISE EXCEPTION 'member batch ordinal' USING ERRCODE='55000'; END IF;
        u:=(e->>'uid')::bigint; kind:=e->>'kind'; changed:=(e->>'changed')::boolean;
        prev:=e->'before'; next_state:=e->'after';
        expected_target:=i.normalized_input->'targets'->(ord-1);
        IF (i.mutation_kind='roles' AND ((expected_target->>0)::bigint<>u
              OR (next_state->>2)::integer<>(expected_target->>1)::integer))
            OR (i.mutation_kind<>'roles' AND (expected_target#>>'{}')::bigint<>u)
            OR NOT EXISTS(SELECT 1 FROM public.enterprise_group_system_mutation_target
                   WHERE operation_id=op AND user_id=u)
            OR (u=i.owner_uid AND kind IN ('revoke','role_changed','role_unchanged'))
            OR changed IS DISTINCT FROM (prev<>next_state) THEN
            RAISE EXCEPTION 'member batch target' USING ERRCODE='55000';
        END IF;
        IF NOT ((i.mutation_kind='add' AND kind IN ('admit','rejoin','already_member'))
           OR (i.mutation_kind='remove' AND kind IN ('revoke','already_absent'))
           OR (i.mutation_kind='roles' AND kind IN ('role_changed','role_unchanged'))) THEN
            RAISE EXCEPTION 'member batch effect kind' USING ERRCODE='55000';
        END IF;
        SELECT COALESCE(max(member_version),0) INTO r FROM public.msg_journal_c2g_member_revocation
         WHERE group_id=i.group_id AND cutover_epoch=i.cutover_epoch AND user_id=u;
        SELECT COALESCE(max(member_version),0) INTO j FROM public.msg_journal_c2g_member_rejoin
         WHERE group_id=i.group_id AND cutover_epoch=i.cutover_epoch AND user_id=u;
        SELECT status,CASE role WHEN 4 THEN 5 WHEN 5 THEN 4 ELSE role END INTO old_status,old_rank
         FROM public.group_member WHERE group_id=i.group_id AND user_id=u;
        IF r>j THEN actual:=jsonb_build_array('revoked',r);
        ELSIF old_status=1 THEN actual:=jsonb_build_array('active',greatest(1,j),old_rank);
        ELSE actual:=jsonb_build_array('absent'); END IF;
        IF actual<>prev THEN RAISE EXCEPTION 'member batch initial/current snapshot mismatch' USING ERRCODE='55000'; END IF;
        IF changed THEN
            seq:=(e->>'seq')::bigint; event:=e->>'event_id';
            IF seq<=seq_prev OR event IS NULL OR length(event)>256 THEN
               RAISE EXCEPTION 'member batch control coordinate' USING ERRCODE='55000';
            END IF;
            seq_prev:=seq;
            CASE kind
            WHEN 'admit' THEN
                IF NOT(next_state=jsonb_build_array('active',1,1)) OR old_status IS NOT NULL THEN
                    -- A retained legacy inactive PG row outside the Journal
                    -- baseline requires separate exact reconciliation; no raw
                    -- rewrite of a fenced historical row here.
                    RAISE EXCEPTION 'member admission legacy row conflict' USING ERRCODE='55000';
                END IF;
                member_id:=(e->>'member_id')::bigint;
                INSERT INTO public.group_member(id,group_id,user_id,role,is_join,join_mode,status,created_at,updated_at)
                  VALUES(member_id,i.group_id,u,1,true,'journal_admission',1,clock_timestamp(),clock_timestamp());
                INSERT INTO public.group_member_generation(group_id,user_id,generation_no,start_seq)
                  SELECT i.group_id,u,COALESCE(max(generation_no),0)+1,bound+1
                    FROM public.group_member_generation WHERE group_id=i.group_id AND user_id=u;
            WHEN 'rejoin' THEN
                IF old_status IS DISTINCT FROM 1 OR next_state<>jsonb_build_array('active',r+1,1) THEN
                    RAISE EXCEPTION 'member rejoin snapshot mismatch' USING ERRCODE='55000';
                END IF;
                INSERT INTO public.msg_journal_c2g_member_rejoin(group_id,cutover_epoch,user_id,member_version,
                    journal_position,partition_seq,event_id)
                  VALUES(i.group_id,i.cutover_epoch,u,r+1,jpos,seq,event);
                -- Only role+updated_at permitted by existing definer role guard.
                UPDATE public.group_member SET role=1,updated_at=clock_timestamp()
                  WHERE group_id=i.group_id AND user_id=u AND status=1;
                -- Mute update is separate (no role/status/group identity update).
                UPDATE public.group_member SET mute_until=NULL WHERE group_id=i.group_id AND user_id=u;
                -- Historical open interval from old projector is closed at the
                -- prior revocation boundary only when proven; if missing closed
                -- history, refuse rather than use current join time to widen it.
                IF EXISTS(SELECT 1 FROM public.group_member_generation
                      WHERE group_id=i.group_id AND user_id=u AND end_seq IS NULL) THEN
                    RAISE EXCEPTION 'member previous history interval unresolved' USING ERRCODE='55000';
                END IF;
                INSERT INTO public.group_member_generation(group_id,user_id,generation_no,start_seq)
                  SELECT i.group_id,u,COALESCE(max(generation_no),0)+1,bound+1
                    FROM public.group_member_generation WHERE group_id=i.group_id AND user_id=u;
            WHEN 'revoke' THEN
                IF next_state<>jsonb_build_array('revoked',(prev->>1)::bigint+1) THEN
                    RAISE EXCEPTION 'member revocation version mismatch' USING ERRCODE='55000';
                END IF;
                INSERT INTO public.msg_journal_c2g_member_revocation(group_id,cutover_epoch,user_id,member_version,partition_seq)
                  VALUES(i.group_id,i.cutover_epoch,u,(next_state->>1)::bigint,seq);
                UPDATE public.group_member_generation SET end_seq=bound,close_reason='admin_remove',updated_at=clock_timestamp()
                  WHERE group_id=i.group_id AND user_id=u AND end_seq IS NULL;
            WHEN 'role_changed' THEN
                new_rank:=(next_state->>2)::integer;
                IF new_rank NOT BETWEEN 1 AND 4 OR (next_state->>1)::bigint<>(prev->>1)::bigint
                   OR old_rank=5 OR old_status IS DISTINCT FROM 1 THEN
                    RAISE EXCEPTION 'member role snapshot mismatch' USING ERRCODE='55000';
                END IF;
                UPDATE public.group_member SET role=CASE new_rank WHEN 4 THEN 5 ELSE new_rank END,
                    updated_at=clock_timestamp() WHERE group_id=i.group_id AND user_id=u AND status=1;
            ELSE RAISE EXCEPTION 'unexpected changed member effect' USING ERRCODE='55000';
            END CASE;
        END IF;
    END LOOP;
    IF NOT public.fn_msg_journal_c2g_refresh_member_count(i.group_id) THEN RETURN false; END IF;
    SELECT member_count INTO target_count FROM public."group" WHERE id=i.group_id;
    UPDATE public.enterprise_group_system_mutation_intent SET state='projected',
      projection_summary=jsonb_build_object('member_count',target_count,'backfilled_workspace_members',
          jsonb_array_length(COALESCE(i.normalized_input->'backfill','[]'::jsonb))),updated_at=clock_timestamp()
      WHERE operation_id=op AND receipt_digest=dg AND state='decided' AND decision='committed';
    RETURN FOUND;
END $$;
ALTER FUNCTION public.fn_egsm_apply_projection(bytea,bytea,jsonb,bigint) OWNER TO v5_fn_owner;
REVOKE ALL ON FUNCTION public.fn_egsm_apply_projection(bytea,bytea,jsonb,bigint) FROM PUBLIC;
GRANT EXECUTE ON FUNCTION public.fn_egsm_apply_projection(bytea,bytea,jsonb,bigint) TO imboy_journal_role_projector;

-- Followup control events verify exact already-projected receipt via the
-- trusted reader; no security-definer member write, no duplicate effect.
CREATE FUNCTION public.fn_egsm_projected_receipt(op bytea,dg bytea)
RETURNS bytea LANGUAGE sql SECURITY DEFINER STRICT
SET search_path=pg_catalog,public AS $$
    SELECT receipt_bytes FROM public.enterprise_group_system_mutation_intent
    WHERE operation_id=op AND receipt_digest=dg AND decision='committed'
      AND state IN ('projected','published','completed')
$$;
ALTER FUNCTION public.fn_egsm_projected_receipt(bytea,bytea) OWNER TO v5_fn_owner;
REVOKE ALL ON FUNCTION public.fn_egsm_projected_receipt(bytea,bytea) FROM PUBLIC;
GRANT EXECUTE ON FUNCTION public.fn_egsm_projected_receipt(bytea,bytea) TO imboy_journal_role_projector;
