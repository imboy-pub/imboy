-- 迁移 00000392 down: 对称回滚——按 00000380 up 原样重建 enterprise_group_source_grant
-- （空表结构 + no-delete 触发器 + 判定索引），使升级重放链 380→392 可双向走通。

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

CREATE INDEX IF NOT EXISTS i_egsg_org_source ON public.enterprise_group_source_grant
    USING btree (organization_id, source_kind, source_id, grant_kind);
CREATE INDEX IF NOT EXISTS i_egsg_group ON public.enterprise_group_source_grant
    USING btree (group_id);
CREATE INDEX IF NOT EXISTS i_egsg_source_status ON public.enterprise_group_source_grant
    USING btree (source_kind, source_id, status);
