-- New ordinary personal groups require a committed, recoverable Journal cutover.
-- An intent does not grant message or membership authority.  The coordinator
-- derives the immutable baseline under the same group/channel lock as 317.
CREATE TABLE public.msg_journal_c2g_activation_intent (
    group_id bigint PRIMARY KEY CHECK (group_id > 0),
    tenant varchar(128) NOT NULL CHECK (octet_length(tenant) BETWEEN 1 AND 128),
    created_at timestamptz NOT NULL DEFAULT clock_timestamp()
);
ALTER TABLE public.msg_journal_c2g_activation_intent OWNER TO v5_fn_owner;
REVOKE ALL ON public.msg_journal_c2g_activation_intent FROM PUBLIC;
GRANT SELECT, INSERT, DELETE ON public.msg_journal_c2g_activation_intent TO v5_app_runtime;

-- Least-privilege canonical preparation. Runtime must already hold the
-- documented channel table lock (blocks the conflicting management bind)
-- in this transaction; this function takes the group row lock itself.
-- The caller cannot supply an epoch, role list, sequence or arbitrary baseline.
GRANT SELECT (conv_key, seq) ON public.msg_store_seq TO v5_fn_owner;
GRANT SELECT (mute_until) ON public.group_member TO v5_fn_owner;
CREATE FUNCTION public.fn_msg_journal_c2g_prepare_activation(
    target_group bigint, target_tenant text
) RETURNS bigint LANGUAGE plpgsql STRICT SECURITY DEFINER
SET search_path=pg_catalog,public AS $$
DECLARE
    baseline jsonb;
    high_water bigint;
    existing_epoch bigint;
BEGIN
    IF NOT EXISTS (
        SELECT 1 FROM pg_catalog.pg_locks
        WHERE pid=pg_backend_pid() AND relation='public.channel'::regclass
          AND granted AND mode IN ('RowExclusiveLock','ShareRowExclusiveLock','ExclusiveLock','AccessExclusiveLock')
    ) THEN
        RAISE EXCEPTION 'activation requires channel management lock' USING ERRCODE='55000';
    END IF;
    IF NOT EXISTS (
        SELECT 1 FROM public."group" g
        WHERE g.id=target_group AND g.status=1 AND g.scope='personal' AND g.e2ee_mode=0
          AND NOT EXISTS (SELECT 1 FROM public.channel c WHERE c.discussion_group_id=g.id)
        FOR UPDATE OF g
    ) THEN RETURN NULL; END IF;
    IF NOT EXISTS (
        SELECT 1 FROM public.msg_journal_c2g_activation_intent i
        WHERE i.group_id=target_group AND i.tenant=target_tenant
    ) THEN RETURN NULL; END IF;
    SELECT c.cutover_epoch INTO existing_epoch
    FROM public.msg_journal_c2g_cutover c WHERE c.group_id=target_group;
    IF FOUND THEN RETURN existing_epoch; END IF;

    SELECT jsonb_object_agg(user_id::text,jsonb_build_object(
        'muted_until_ms',greatest(0,coalesce(floor(extract(epoch FROM mute_until)*1000),0))::bigint))
    INTO baseline FROM (
        SELECT gm.user_id,gm.mute_until FROM public.group_member gm
        WHERE gm.group_id=target_group AND gm.status=1 AND gm.role>=1 LIMIT 5001
    ) members HAVING count(*) BETWEEN 1 AND 5000 AND count(DISTINCT user_id)=count(*);
    IF baseline IS NULL THEN RETURN NULL; END IF;

    SELECT coalesce((SELECT seq FROM public.msg_store_seq WHERE conv_key=('c2g:' || target_group::text)),0)
    INTO high_water;
    INSERT INTO public.msg_journal_c2g_cutover(group_id,cutover_epoch,pg_high_water_seq,member_baseline)
    VALUES(target_group,1,high_water,baseline)
    ON CONFLICT (group_id) DO NOTHING;
    SELECT c.cutover_epoch INTO existing_epoch
      FROM public.msg_journal_c2g_cutover c WHERE c.group_id=target_group;
    RETURN existing_epoch;
END
$$;
ALTER FUNCTION public.fn_msg_journal_c2g_prepare_activation(bigint,text) OWNER TO v5_fn_owner;
REVOKE ALL ON FUNCTION public.fn_msg_journal_c2g_prepare_activation(bigint,text) FROM PUBLIC;
GRANT EXECUTE ON FUNCTION public.fn_msg_journal_c2g_prepare_activation(bigint,text) TO v5_app_runtime;

-- A valid face-to-face invitation may enroll a new member after the group
-- has been activated.  Preserve the server-resolved join-mode fact in the
-- existing durable admission intent.  Other admission modes are unchanged.
ALTER TABLE public.msg_journal_c2g_member_admission_intent
    ADD COLUMN join_mode varchar(32) NOT NULL DEFAULT 'journal_admission'
    CHECK (join_mode IN ('journal_admission','face2face_join'));
CREATE OR REPLACE FUNCTION public.fn_msg_journal_c2g_project_member_admission(
    target_group bigint, target_epoch bigint, target_user bigint,
    operation_token text, member_id bigint
) RETURNS integer LANGUAGE plpgsql SECURITY DEFINER SET search_path=pg_catalog,public AS $$
DECLARE
    intent_max integer;
    intent_join_mode text;
    active_count bigint;
BEGIN
    -- 已投影（成员行 active 且未被 revocation 覆盖）→ 幂等返回。
    IF EXISTS (
        SELECT 1 FROM public.group_member gm
        WHERE gm.group_id=target_group AND gm.user_id=target_user AND gm.status=1
          AND public.fn_msg_journal_c2g_current_member(gm.group_id, gm.user_id)
    ) THEN
        RETURN 0;
    END IF;

    -- 任何成员行存在但上式不成立：retained 行（历史冲突）或已被踢（revocation
    -- 在案）。这两类的语义属于 rejoin 合同，join 入口不得改写 → 显式 NULL。
    IF EXISTS (
        SELECT 1 FROM public.group_member gm
        WHERE gm.group_id=target_group AND gm.user_id=target_user
    ) THEN
        RETURN NULL;
    END IF;

    SELECT i.max_members,i.join_mode INTO intent_max,intent_join_mode
    FROM public.msg_journal_c2g_member_admission_intent i
    WHERE i.group_id=target_group AND i.cutover_epoch=target_epoch
      AND i.user_id=target_user
      AND i.token=operation_token
      AND operation_token LIKE 'member-admit:%';
    IF NOT FOUND THEN RETURN NULL; END IF;

    -- 容量在群行锁下复核（staging 阶段已在同一把锁下预留；此处防御
    -- member_max 被收缩等手工干预）。
    IF NOT EXISTS (
        SELECT 1 FROM public."group" g
        WHERE g.id=target_group AND g.status=1 FOR UPDATE
    ) THEN
        RETURN NULL;
    END IF;
    SELECT count(gm.group_id) INTO active_count
    FROM public.group_member gm
    WHERE gm.group_id=target_group AND gm.status=1
      AND public.fn_msg_journal_c2g_current_member(gm.group_id, gm.user_id);
    IF active_count >= intent_max THEN
        RAISE EXCEPTION 'member admission capacity exceeded' USING ERRCODE = '55000';
    END IF;

    INSERT INTO public.group_member(id,group_id,user_id,role,is_join,join_mode,status,created_at,updated_at)
    VALUES(member_id,target_group,target_user,1,true,intent_join_mode,1,now(),now());
    RETURN 1;
END
$$;
