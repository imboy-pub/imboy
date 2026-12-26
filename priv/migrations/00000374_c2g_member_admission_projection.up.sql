-- F-1（IMBOY-PG30-RELEASE-REKEY-20261216 v5.1 / 车道 A3）：
-- 已 cutover 普通群的成员加入走 Journal admission：
--   PG intent 暂存（本表）→ WAL set_group_member（成员权威落 Ra）
--   → SECURITY DEFINER 投影行（绕开 00000340 的 INSERT fence 豁免通道，
--     与 fn_msg_journal_c2g_project_channel_admission 同一授权形态）。
-- 不触碰 00000328/00000340 的 fence 触发器：UPDATE/DELETE 对 cutover 群
-- 仍然绝对拒绝，成员快照合同（冻结 baseline + 世代/revocation 账本）不变。
CREATE TABLE public.msg_journal_c2g_member_admission_intent (
    group_id bigint NOT NULL REFERENCES public.msg_journal_c2g_cutover(group_id),
    cutover_epoch bigint NOT NULL CHECK (cutover_epoch > 0),
    user_id bigint NOT NULL CHECK (user_id > 0),
    token varchar(128) NOT NULL UNIQUE CHECK (token LIKE 'member-admit:%'),
    max_members integer NOT NULL CHECK (max_members BETWEEN 1 AND 5000),
    PRIMARY KEY (group_id, cutover_epoch, user_id)
);
ALTER TABLE public.msg_journal_c2g_member_admission_intent OWNER TO v5_fn_owner;
REVOKE ALL ON public.msg_journal_c2g_member_admission_intent FROM PUBLIC;
GRANT SELECT, INSERT, DELETE ON public.msg_journal_c2g_member_admission_intent TO v5_app_runtime;

-- 投影函数：Journal 权威已确认成员（imboy_journal:group_member_status = active）
-- 之后调用。0 = 已投影（幂等重放）；1 = 新插入投影行；NULL = intent/token 不匹配
-- （调用方必须中止事务，不得静默成功）。容量满 → 55000 显式异常（拒绝，不回退
-- WAL：成员权威在 Journal，容量是 PG 侧快照合同，由 operator 处理悬置 intent）。
CREATE FUNCTION public.fn_msg_journal_c2g_project_member_admission(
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
ALTER FUNCTION public.fn_msg_journal_c2g_project_member_admission(bigint,bigint,bigint,text,bigint)
    OWNER TO v5_fn_owner;
REVOKE ALL ON FUNCTION public.fn_msg_journal_c2g_project_member_admission(bigint,bigint,bigint,text,bigint)
    FROM PUBLIC;
GRANT EXECUTE ON FUNCTION public.fn_msg_journal_c2g_project_member_admission(bigint,bigint,bigint,text,bigint)
    TO v5_app_runtime;
