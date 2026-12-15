-- 00000378_organization_direct_conversation_message.down.sql
-- 回滚 T22 的会话维度与成员可见性。
--   已写入的企业单聊行会失去会话键（两列被删除后无法再与个人消息区分），
--   可见性起点不可恢复。物理 down 仅限隔离迁移演练库。

DROP TRIGGER IF EXISTS trg_organization_direct_conversation_visibility ON public.organization_member;
DROP FUNCTION IF EXISTS fn_organization_direct_conversation_visibility();

DROP TABLE IF EXISTS public.organization_direct_conversation_visibility;

DROP INDEX IF EXISTS public.i_msg_store_orgdm;
DROP INDEX IF EXISTS public.i_msg_c2c_orgdm;

ALTER TABLE IF EXISTS public.msg_store
    DROP CONSTRAINT IF EXISTS ck_msg_store_conversation;

ALTER TABLE IF EXISTS public.msg_store
    DROP COLUMN IF EXISTS conversation_id,
    DROP COLUMN IF EXISTS conversation_kind;

ALTER TABLE IF EXISTS public.msg_c2c
    DROP CONSTRAINT IF EXISTS ck_msg_c2c_conversation;

ALTER TABLE IF EXISTS public.msg_c2c
    DROP COLUMN IF EXISTS conversation_id,
    DROP COLUMN IF EXISTS conversation_kind;

ALTER TABLE IF EXISTS public.msg_store_staging
    DROP CONSTRAINT IF EXISTS ck_msg_store_staging_conversation;

ALTER TABLE IF EXISTS public.msg_store_staging
    DROP COLUMN IF EXISTS conversation_id,
    DROP COLUMN IF EXISTS conversation_kind;
