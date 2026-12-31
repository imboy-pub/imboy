-- Never roll back an open activation intent: it may already have created a
-- committed fence.  The 317 fence and approved existing groups are not removed.
DO $$ BEGIN
    IF EXISTS (SELECT 1 FROM public.msg_journal_c2g_activation_intent) THEN
        RAISE EXCEPTION 'cannot remove outstanding c2g activation intents' USING ERRCODE='55000';
    END IF;
END $$;
-- Refuse downgrade while the new join-mode fact is still awaiting projection.
DO $$ BEGIN
    IF EXISTS (SELECT 1 FROM public.msg_journal_c2g_member_admission_intent
               WHERE join_mode='face2face_join') THEN
        RAISE EXCEPTION 'cannot remove outstanding face-to-face admissions' USING ERRCODE='55000';
    END IF;
END $$;
DROP FUNCTION public.fn_msg_journal_c2g_prepare_activation(bigint,text);
REVOKE SELECT (conv_key, seq) ON public.msg_store_seq FROM v5_fn_owner;
REVOKE SELECT (mute_until) ON public.group_member FROM v5_fn_owner;
-- Scope/status privileges were already assigned by earlier migrations, do not revoke them.
DROP TABLE public.msg_journal_c2g_activation_intent;

CREATE OR REPLACE FUNCTION public.fn_msg_journal_c2g_project_member_admission(
    target_group bigint, target_epoch bigint, target_user bigint,
    operation_token text, member_id bigint
) RETURNS integer LANGUAGE plpgsql SECURITY DEFINER SET search_path=pg_catalog,public AS $$
DECLARE
    intent_max integer;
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

    SELECT i.max_members INTO intent_max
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
    VALUES(member_id,target_group,target_user,1,true,'journal_admission',1,now(),now());
    RETURN 1;
END
$$;
ALTER TABLE public.msg_journal_c2g_member_admission_intent DROP COLUMN join_mode;
