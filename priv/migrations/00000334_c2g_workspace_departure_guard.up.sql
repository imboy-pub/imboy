ALTER TABLE public.msg_journal_c2g_parent_authority_intent
    DROP CONSTRAINT msg_journal_c2g_parent_authority_intent_state_check,
    ADD CONSTRAINT msg_journal_c2g_parent_authority_intent_state_check
        CHECK (state IN ('reserved','held','ready','published'));
DROP INDEX public.idx_c2g_parent_authority_unfinished;
CREATE UNIQUE INDEX idx_c2g_parent_authority_unfinished
    ON public.msg_journal_c2g_parent_authority_intent(group_id)
    WHERE state IN ('reserved','held','ready');

CREATE OR REPLACE FUNCTION public.fn_workspace_member_remove_guard() RETURNS trigger
    LANGUAGE plpgsql SET search_path=pg_catalog,public
    AS $$
BEGIN
    IF TG_OP = 'UPDATE' AND NEW.status <> 'removed' THEN
        RETURN NEW;  -- 仅约束 active → removed 的移除方向（恢复 active 不受限）
    END IF;
    IF EXISTS (
        SELECT 1
          FROM public.group_member gm
          JOIN public."group" g ON g.id = gm.group_id
         WHERE g.workspace_id = OLD.workspace_id
           AND g.scope = 'workspace'
           AND gm.user_id = OLD.user_id
           AND gm.status = 1
           AND (
               NOT EXISTS (
                   SELECT 1 FROM public.msg_journal_c2g_parent_authority_intent pending
                   JOIN public.msg_journal_c2g_cutover cutover
                     ON cutover.group_id=pending.group_id AND cutover.cutover_epoch=pending.cutover_epoch
                   WHERE pending.group_id=gm.group_id AND pending.state IN ('held','ready')
               )
               OR public.fn_msg_journal_c2g_current_member(gm.group_id,gm.user_id)
           )
    ) THEN
        RAISE EXCEPTION
            'workspace_member 移除保护：用户 % 在 workspace % 仍有 active 的 workspace 群成员关系，'
            '不能移除其工作区成员身份（Group Member ⊆ Workspace Member）',
            OLD.user_id, OLD.workspace_id
            USING ERRCODE = '23514',
                  CONSTRAINT = 'trg_workspace_member_remove_guard',
                  HINT = '同一事务内先禁用/移除该用户在 workspace 群中的 active 成员记录，再移除工作区成员';
    END IF;
    RETURN NEW;
END;
$$;
