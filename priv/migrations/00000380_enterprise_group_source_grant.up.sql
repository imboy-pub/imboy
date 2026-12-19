-- 迁移 00000380 up: enterprise_group_source_grant —— 企业群来源授权（T04 群来源归属）。
--
-- 背景：enterprise_group_origin（00000140）application_id NOT NULL，无法承载
-- integration_system（ibs_）来源的群归属；本表以 (source_kind, source_id) 二元
-- 组建模来源（application | integration_system），并建模三态授权：
--   creator —— 建群同事务写入（每群每来源至多一行），INT-05/06/20/18/27 管理
--              与读权、INT-26 系统行集的判定基础；
--   manage  —— 显式管理授权（含读）；
--   send    —— 发信授权（消费方为系统消息白名单，后续卡接线）。
-- 撤权即时生效：所有判定 SQL 请求事务内现查 status='active'，无缓存通道。
-- 行禁止物理删除（BEFORE DELETE 触发器 23514，对齐 00000140 纪律；撤权走
-- status='revoked' 软撤，证据只增不减）。
-- 无回填：新企业均走新链路；存量 App origin 行照旧读 enterprise_group_origin，
-- 历史不双写。

SET LOCAL lock_timeout = '5s';

CREATE TABLE IF NOT EXISTS public.enterprise_group_source_grant (
    group_id         bigint                   NOT NULL,
    organization_id  bigint                   NOT NULL,
    workspace_id     bigint                   NOT NULL,
    source_kind      text                     NOT NULL,
    source_id        bigint                   NOT NULL,
    grant_kind       text                     NOT NULL,
    status           text                     DEFAULT 'active' NOT NULL,
    revoked_at       timestamp with time zone,
    created_at       timestamp with time zone DEFAULT CURRENT_TIMESTAMP NOT NULL,
    updated_at       timestamp with time zone,
    CONSTRAINT uq_egsg UNIQUE (group_id, source_kind, source_id, grant_kind),
    CONSTRAINT ck_egsg_source_kind CHECK (source_kind = ANY (ARRAY['application'::text, 'integration_system'::text])),
    CONSTRAINT ck_egsg_grant_kind CHECK (grant_kind = ANY (ARRAY['creator'::text, 'manage'::text, 'send'::text])),
    CONSTRAINT ck_egsg_status CHECK (status = ANY (ARRAY['active'::text, 'revoked'::text])),
    CONSTRAINT fk_egsg_group FOREIGN KEY (group_id)
        REFERENCES public."group"(id) ON DELETE RESTRICT,
    CONSTRAINT fk_egsg_workspace FOREIGN KEY (workspace_id)
        REFERENCES public.workspace(id) ON DELETE RESTRICT,
    CONSTRAINT fk_egsg_organization FOREIGN KEY (organization_id)
        REFERENCES public.organization(id) ON DELETE RESTRICT
);

COMMENT ON TABLE public.enterprise_group_source_grant IS
    '企业群来源授权（T04 群来源归属）：(source_kind, source_id) 对某群的 creator/manage/send 三态授权；行禁止物理删除，撤权走 status=revoked（判定现查 active，撤权即时生效）';
COMMENT ON COLUMN public.enterprise_group_source_grant.source_kind IS '来源类型: application（历史 App 凭证域，已退役）| integration_system（ibs_ 系统来源）';
COMMENT ON COLUMN public.enterprise_group_source_grant.source_id IS '来源 ID：source_kind=application 时为 application.id，integration_system 时为 enterprise_integration_system.id';
COMMENT ON COLUMN public.enterprise_group_source_grant.grant_kind IS '授权类型: creator（建群归因，每群每来源至多一行）| manage（显式管理授权，含读）| send（发信授权）';
COMMENT ON COLUMN public.enterprise_group_source_grant.status IS '生命周期: active 有效 | revoked 已撤销（revoked_at 钉死撤销时间；重新授权可置回 active）';

-- 行禁止物理删除（撤权走 status='revoked' 软撤；证据只增不减）。
CREATE OR REPLACE FUNCTION public.fn_egsg_no_delete() RETURNS trigger
    LANGUAGE plpgsql SET search_path=pg_catalog,public
    AS $$
BEGIN
    RAISE EXCEPTION 'enterprise_group_source_grant 行禁止物理删除（撤权走 status=revoked）'
        USING ERRCODE = '23514';
END;
$$;

DROP TRIGGER IF EXISTS trg_egsg_no_delete ON public.enterprise_group_source_grant;
CREATE TRIGGER trg_egsg_no_delete
    BEFORE DELETE ON public.enterprise_group_source_grant
    FOR EACH ROW EXECUTE FUNCTION public.fn_egsg_no_delete();

-- 判定/行集索引：org+来源定位（管理面）；群定位（详情/成员读面）；来源+状态行集（INT-26 系统行集）。
CREATE INDEX IF NOT EXISTS i_egsg_org_source ON public.enterprise_group_source_grant
    USING btree (organization_id, source_kind, source_id, grant_kind);
CREATE INDEX IF NOT EXISTS i_egsg_group ON public.enterprise_group_source_grant
    USING btree (group_id);
CREATE INDEX IF NOT EXISTS i_egsg_source_status ON public.enterprise_group_source_grant
    USING btree (source_kind, source_id, status);
