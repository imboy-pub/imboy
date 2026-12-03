-- 00000306_enterprise_owner_claim.down.sql (BE17) — mirrors the up contract.
-- Fail-closed guard (ADR-000-14 F-1.4): any pending_claim row blocks the
-- rollback; only when every organization is 'claimed' may NOT NULL be
-- restored and pre-306 invariants be reinstated verbatim (00000095/113/126/127
-- form). Function/trigger bodies below are the pre-306 originals.
SET lock_timeout = '5s';
SET statement_timeout = '15min';

DO $$
DECLARE
    v_pending bigint;
BEGIN
    SELECT count(*) INTO v_pending
      FROM organization
     WHERE owner_claim_status = 'pending_claim';
    IF v_pending > 0 THEN
        RAISE EXCEPTION
            '迁移 00000306 回滚拒绝：% 个 organization 处于 pending_claim（策略 A 自动创建的待认领企业），'
            '须先完成 Owner 认领或专案清理后才能恢复 owner_id NOT NULL',
            v_pending
            USING ERRCODE = '23514', CONSTRAINT = 'organization_owner_claim_down_guard';
    END IF;
END
$$;

-- Restore pre-306 org-side invariant (00000127 original body verbatim).
CREATE OR REPLACE FUNCTION fn_organization_owner_invariant() RETURNS trigger
    LANGUAGE plpgsql
    AS $$
DECLARE
    v_org_id            bigint;
    v_owner_id          bigint;
    v_human_owner_count integer;
    v_owner_user_id     bigint;
BEGIN
    IF TG_OP = 'DELETE' THEN
        RETURN NULL;
    END IF;
    v_org_id   := NEW.id;
    v_owner_id := NEW.owner_id;

    SELECT count(*), min(om.user_id)
      INTO v_human_owner_count, v_owner_user_id
      FROM organization_member om
      JOIN "user" u ON u.id = om.user_id
     WHERE om.organization_id = v_org_id
       AND om.role = 'owner'
       AND om.status = 'active'
       AND u.account_type = 0;

    IF v_human_owner_count <> 1 THEN
        RAISE EXCEPTION
            'organization % 提交校验失败：必须恰好一个 active Human owner（实际 % 个）',
            v_org_id, v_human_owner_count
            USING ERRCODE = '23514',
                  CONSTRAINT = 'trg_organization_owner_invariant',
                  COLUMN = 'owner_id',
                  TABLE = 'organization';
    END IF;
    IF v_owner_user_id <> v_owner_id THEN
        RAISE EXCEPTION
            'organization % 提交校验失败：active Human owner % 与 owner_id % 投影不一致',
            v_org_id, v_owner_user_id, v_owner_id
            USING ERRCODE = '23514',
                  CONSTRAINT = 'trg_organization_owner_invariant',
                  COLUMN = 'owner_id',
                  TABLE = 'organization';
    END IF;
    RETURN NULL;
END;
$$;

DROP TRIGGER IF EXISTS trg_organization_owner_invariant ON organization;
CREATE CONSTRAINT TRIGGER trg_organization_owner_invariant
    AFTER INSERT OR UPDATE OF owner_id ON organization
    DEFERRABLE INITIALLY DEFERRED
    FOR EACH ROW
    EXECUTE FUNCTION fn_organization_owner_invariant();

COMMENT ON TRIGGER trg_organization_owner_invariant ON organization IS
    '提交时校验恰好一个 active Human owner 且 = owner_id（C04 SOURCE OF TRUTH 最终防线）';

-- Restore pre-306 member-side invariant (00000127 original body verbatim).
CREATE OR REPLACE FUNCTION fn_organization_member_owner_invariant() RETURNS trigger
    LANGUAGE plpgsql
    AS $$
DECLARE
    v_org_id            bigint;
    v_owner_id          bigint;
    v_human_owner_count integer;
    v_owner_user_id     bigint;
BEGIN
    IF TG_OP = 'DELETE' THEN
        v_org_id := OLD.organization_id;
    ELSE
        v_org_id := NEW.organization_id;
    END IF;

    SELECT o.owner_id INTO v_owner_id
      FROM organization o
     WHERE o.id = v_org_id;
    IF v_owner_id IS NULL THEN
        RETURN NULL;
    END IF;

    SELECT count(*), min(om.user_id)
      INTO v_human_owner_count, v_owner_user_id
      FROM organization_member om
      JOIN "user" u ON u.id = om.user_id
     WHERE om.organization_id = v_org_id
       AND om.role = 'owner'
       AND om.status = 'active'
       AND u.account_type = 0;

    IF v_human_owner_count <> 1 OR v_owner_user_id <> v_owner_id THEN
        RAISE EXCEPTION
            'organization_member 提交校验失败：organization % 必须恰好一个 active Human owner（实际 % 个）且与 owner_id % 一致',
            v_org_id, v_human_owner_count, v_owner_id
            USING ERRCODE = '23514',
                  CONSTRAINT = 'trg_organization_member_owner_invariant',
                  COLUMN = 'role',
                  TABLE = 'organization_member';
    END IF;
    RETURN NULL;
END;
$$;

DROP TRIGGER IF EXISTS trg_organization_member_owner_invariant ON organization_member;
CREATE CONSTRAINT TRIGGER trg_organization_member_owner_invariant
    AFTER INSERT OR UPDATE OF role, status OR DELETE ON organization_member
    DEFERRABLE INITIALLY DEFERRED
    FOR EACH ROW
    EXECUTE FUNCTION fn_organization_member_owner_invariant();

COMMENT ON TRIGGER trg_organization_member_owner_invariant ON organization_member IS
    '提交时校验所属 organization 恰好一个 active Human owner 且 = owner_id（C04 成员侧防线）';

-- Restore the pre-306 00000113 sync trigger body (owner member row sync
-- without the pending_claim skip; original verbatim).
CREATE OR REPLACE FUNCTION fn_organization_owner_member_sync() RETURNS trigger
    LANGUAGE plpgsql
    AS $$
BEGIN
    INSERT INTO organization_member (
        organization_id, user_id, role, joined_at, status, created_at, updated_at
    ) VALUES (
        NEW.id, NEW.owner_id, 'owner', CURRENT_TIMESTAMP, 'active',
        CURRENT_TIMESTAMP, CURRENT_TIMESTAMP
    )
    ON CONFLICT (organization_id, user_id) DO UPDATE
       SET role = 'owner', status = 'active', updated_at = CURRENT_TIMESTAMP;
    RETURN NEW;
END;
$$;

COMMENT ON FUNCTION fn_organization_owner_member_sync() IS
    'organization.owner_id 暂时保留为主 Owner 兼容锚点；新增或转移时同步成员行。';

-- Restore the pre-BE17 binding comments (00000299 originals).
COMMENT ON TABLE enterprise_integration_org_binding IS
    'Third-party system to internal organization binding (ADR-02/03, PRD 3.2). '
    'External org ids are source-namespaced by the PK; authority requires admin '
    'Owner confirmation (confirmed_owner_user_id) plus enabled and a live '
    'authorization_expires_at. Auth chain consumers: '
    'enterprise_internal_access_repo integration clauses (BE03).';
COMMENT ON COLUMN enterprise_integration_org_binding.confirmed_owner_user_id IS
    'Trusted Owner/Admin who confirmed the binding via /api/adm only '
    '(ADR-03 / R1 §3: no /api/internal HMAC endpoint may write this column); '
    'confirmation audit attribution mirrors configured_by_adm_user_id';

-- Drop the F-4 claim-evidence marker column.
ALTER TABLE enterprise_directory_organization_source
    DROP CONSTRAINT IF EXISTS enterprise_directory_organization_source_owner_external_user_id_check;
ALTER TABLE enterprise_directory_organization_source
    DROP COLUMN IF EXISTS owner_external_user_id;

-- Drop claim status and restore NOT NULL (guarded fail-closed above).
ALTER TABLE organization DROP CONSTRAINT IF EXISTS ck_organization_claim_owner_pair;
ALTER TABLE organization DROP CONSTRAINT IF EXISTS ck_organization_owner_claim_status;
ALTER TABLE organization DROP COLUMN IF EXISTS owner_claim_status;
ALTER TABLE organization ALTER COLUMN owner_id SET NOT NULL;

COMMENT ON COLUMN organization.owner_id IS
    '机构 Owner 用户ID（首版唯一管理员；出现第二位跨 Workspace 管理员时再扩表）';
