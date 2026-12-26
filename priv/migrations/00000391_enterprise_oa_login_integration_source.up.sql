SET lock_timeout = '5s';
SET statement_timeout = '15min';

-- IMBOY_Internal_API_ROOT R05b/R07（ibs_ 内部 API 根）：
-- enterprise_oa_login_ticket 双源化——R04 后 internal 面 ibs_-only，
-- INT-44 OA 登录票据签发（POST /api/internal/v1/oa/login/tickets）由
-- integration system 凭证调用。App 臂逐字保留（原 NOT NULL 语义对
-- App 行不变），系统臂以 (integration_system_id, integration_key_id,
-- organization_id) 平行落位；source_kind/source_id 为生成列，与
-- 00000303/00000304 目录双源同款。

ALTER TABLE enterprise_oa_login_ticket
    ADD COLUMN integration_system_id bigint,
    ADD COLUMN integration_key_id bigint,
    ADD COLUMN organization_id bigint,
    ADD COLUMN source_kind text GENERATED ALWAYS AS (
        CASE WHEN application_id IS NOT NULL THEN 'application' ELSE 'integration_system' END
    ) STORED NOT NULL,
    ADD COLUMN source_id bigint GENERATED ALWAYS AS (
        COALESCE(application_id, integration_system_id)
    ) STORED NOT NULL,
    ADD CONSTRAINT ck_eolt_source_fk CHECK (
        num_nonnulls(application_id, integration_system_id) = 1 AND source_id > 0
    ),
    ADD CONSTRAINT fk_eolt_src_system FOREIGN KEY (integration_system_id)
        REFERENCES enterprise_integration_system(id) ON DELETE RESTRICT,
    ADD CONSTRAINT fk_eolt_integration_key FOREIGN KEY (integration_key_id)
        REFERENCES enterprise_integration_access_key(id) ON DELETE RESTRICT,
    ADD CONSTRAINT fk_eolt_organization FOREIGN KEY (organization_id)
        REFERENCES organization(id) ON DELETE RESTRICT;

-- 系统票据凭 integration_key 落位；App 票据凭 application credential。
-- 两 FK 输入互斥。
ALTER TABLE enterprise_oa_login_ticket
    ALTER COLUMN application_id DROP NOT NULL,
    ALTER COLUMN credential_id DROP NOT NULL,
    ADD CONSTRAINT ck_eolt_credential_fk CHECK (
        num_nonnulls(credential_id, integration_key_id) = 1
    );

-- 系统票据签发时冻结 binding 决议的组织（审计与 exchange 重校锚点）；
-- App 臂历史语义（audit 以 application_id 为组织代位）零变化。
COMMENT ON COLUMN enterprise_oa_login_ticket.organization_id IS
    'Binding-resolved organization frozen at issue time (system-sourced rows); application rows keep the legacy application_id audit proxy';
