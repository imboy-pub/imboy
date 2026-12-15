-- 00000378_organization_direct_conversation_message.up.sql
-- Enterprise 48H / B 线 T22 密文可靠收发：企业单聊消息的会话维度与成员可见性。
--
-- 企业单聊沿用 Journal 的 C2C 管道与三张消息事实表，以两列可空的会话键分域：
--   conversation_kind  'organization_direct'（目前唯一取值）
--   conversation_id    organization_direct_conversation.id
-- 两列同空（个人消息）或同有（企业单聊）。存量行保持 NULL；个人读取路径以
-- conversation_kind IS NULL 区分，个人视图与企业会话互不可见。
-- msg_c2c / msg_store 是 TimescaleDB hypertable，ADD COLUMN 对已有 chunk 安全
-- （同 00000229 / 00000283 的先例）。两列在存量行上同为 NULL，天然满足「同空同有」，
-- 因此约束一律只加 NOT VALID：对新写入照常强制，且不扫描存量。开启列存的
-- hypertable 不支持 VALIDATE CONSTRAINT（TimescaleDB 2.29.2 实测 0A000），故这两张
-- 表上也不做校验；staging 表不是 hypertable，照常校验。
--
-- organization_direct_conversation_visibility：成员在本组织内「从此刻起的企业
-- 单聊可见」的起点。organization_member 上的触发器维护：成为 active 写当前时间，
-- 变为非 active 或行被删除写 infinity。成员被 suspend / remove / leave 期间产生的
-- 企业单聊消息在恢复资格后不补投、不可见（任务书 T26：重新入职不继承旧授权）。
-- 触发器只读 organization_member 的新旧行、只写本表，不改 organization_member，
-- 不触碰既有触发器。本表故意不对 organization_member 建外键：成员行删除后仍需
-- 保留 infinity 这一事实。

ALTER TABLE IF EXISTS public.msg_store_staging
    ADD COLUMN IF NOT EXISTS conversation_kind varchar(24),
    ADD COLUMN IF NOT EXISTS conversation_id bigint;

DO $$
BEGIN
    IF to_regclass('public.msg_store_staging') IS NOT NULL THEN
        ALTER TABLE public.msg_store_staging
            ADD CONSTRAINT ck_msg_store_staging_conversation
            CHECK ((conversation_kind IS NULL) = (conversation_id IS NULL)) NOT VALID;
        ALTER TABLE public.msg_store_staging VALIDATE CONSTRAINT ck_msg_store_staging_conversation;
    END IF;
END
$$;

ALTER TABLE IF EXISTS public.msg_c2c
    ADD COLUMN IF NOT EXISTS conversation_kind varchar(24),
    ADD COLUMN IF NOT EXISTS conversation_id bigint;

ALTER TABLE public.msg_c2c
    ADD CONSTRAINT ck_msg_c2c_conversation
    CHECK ((conversation_kind IS NULL) = (conversation_id IS NULL)) NOT VALID;

CREATE INDEX IF NOT EXISTS i_msg_c2c_orgdm
    ON public.msg_c2c (conversation_id, conv_seq)
    WHERE conversation_kind = 'organization_direct';

ALTER TABLE IF EXISTS public.msg_store
    ADD COLUMN IF NOT EXISTS conversation_kind varchar(24),
    ADD COLUMN IF NOT EXISTS conversation_id bigint;

ALTER TABLE public.msg_store
    ADD CONSTRAINT ck_msg_store_conversation
    CHECK ((conversation_kind IS NULL) = (conversation_id IS NULL)) NOT VALID;

CREATE INDEX IF NOT EXISTS i_msg_store_orgdm
    ON public.msg_store (conversation_id, conv_seq)
    WHERE conversation_kind = 'organization_direct';

COMMENT ON COLUMN public.msg_store_staging.conversation_kind IS
    '会话种类：organization_direct=企业单聊；NULL=个人消息（与 conversation_id 同空同有）';
COMMENT ON COLUMN public.msg_store_staging.conversation_id IS
    '企业单聊会话 ID（organization_direct_conversation.id）；NULL=个人消息';
COMMENT ON COLUMN public.msg_c2c.conversation_kind IS
    '会话种类：organization_direct=企业单聊；NULL=个人消息（与 conversation_id 同空同有）';
COMMENT ON COLUMN public.msg_c2c.conversation_id IS
    '企业单聊会话 ID（organization_direct_conversation.id）；NULL=个人消息';
COMMENT ON COLUMN public.msg_store.conversation_kind IS
    '会话种类：organization_direct=企业单聊；NULL=个人消息（与 conversation_id 同空同有）';
COMMENT ON COLUMN public.msg_store.conversation_id IS
    '企业单聊会话 ID（organization_direct_conversation.id）；NULL=个人消息';

CREATE TABLE IF NOT EXISTS public.organization_direct_conversation_visibility (
    organization_id bigint NOT NULL,
    user_id         bigint NOT NULL,
    visible_since   timestamp with time zone NOT NULL,
    CONSTRAINT pk_organization_direct_conversation_visibility
        PRIMARY KEY (organization_id, user_id)
);

COMMENT ON TABLE public.organization_direct_conversation_visibility IS
    '成员在本组织内的企业单聊可见起点：accepted_at >= visible_since 的企业单聊消息对该成员可见；'
    'infinity=当前不可见（suspend/remove/leave），-infinity=存量 active 成员（升级前的消息不受限）';

-- 存量成员：active 自升级起全部可见，其余保持不可见。
INSERT INTO public.organization_direct_conversation_visibility(organization_id, user_id, visible_since)
SELECT organization_id, user_id,
       CASE WHEN status = 'active' THEN '-infinity'::timestamptz ELSE 'infinity'::timestamptz END
FROM public.organization_member
ON CONFLICT (organization_id, user_id) DO NOTHING;

CREATE OR REPLACE FUNCTION fn_organization_direct_conversation_visibility()
RETURNS trigger
LANGUAGE plpgsql
AS $$
DECLARE
    v_org   bigint;
    v_user  bigint;
    v_since timestamp with time zone;
BEGIN
    IF TG_OP = 'DELETE' THEN
        v_org := OLD.organization_id;
        v_user := OLD.user_id;
        v_since := 'infinity'::timestamptz;
    ELSIF NEW.status = 'active' THEN
        IF TG_OP <> 'INSERT' AND OLD.status IS NOT DISTINCT FROM 'active' THEN
            -- 仍是 active（例如仅改角色）：可见起点不变。
            RETURN NULL;
        END IF;
        v_org := NEW.organization_id;
        v_user := NEW.user_id;
        v_since := clock_timestamp();
    ELSE
        v_org := NEW.organization_id;
        v_user := NEW.user_id;
        v_since := 'infinity'::timestamptz;
    END IF;

    INSERT INTO public.organization_direct_conversation_visibility(organization_id, user_id, visible_since)
    VALUES (v_org, v_user, v_since)
    ON CONFLICT (organization_id, user_id) DO UPDATE SET visible_since = EXCLUDED.visible_since;

    RETURN NULL;
END;
$$;

COMMENT ON FUNCTION fn_organization_direct_conversation_visibility() IS
    '维护企业单聊可见起点：成为 active 写当前时间，变为非 active 或删除写 infinity；只写 organization_direct_conversation_visibility';

DROP TRIGGER IF EXISTS trg_organization_direct_conversation_visibility ON public.organization_member;
CREATE TRIGGER trg_organization_direct_conversation_visibility
    AFTER INSERT OR UPDATE OF status OR DELETE ON public.organization_member
    FOR EACH ROW EXECUTE FUNCTION fn_organization_direct_conversation_visibility();
