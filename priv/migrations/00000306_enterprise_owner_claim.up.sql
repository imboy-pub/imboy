-- 00000306_enterprise_owner_claim.up.sql (BE17, RUN IMBOY_APP_DECOUPLING_20261203_RUN01)
-- Strategy A (ADR-000-13 / ADR-000-14 F-1): organization.owner_id becomes
-- nullable and gains owner_claim_status; Owner invariants are domain-split by
-- claim status. Existing rows are all 'claimed' (zero drift, backward
-- compatible). Claimed-domain semantics stay verbatim; pending_claim orgs are
-- allowed to have zero active owners (owner_id NULL).
--
-- Also (ADR-000-14 F-2/F-4): the 00000299 binding comment block said binding
-- authority required admin Owner confirmation; that precondition is lifted by
-- F-2 (availability = enabled + not expired + valid key), confirmed_owner_user_id
-- remains as an audit/governance field. And F-4 stores the directory-source
-- owner marker used as trusted claim evidence.
--
-- Migration contract: up = re-runnable, down = safe rollback. No BEGIN/COMMIT
-- here — erlang_migrate wraps a single outer transaction.
-- All constraint/function/trigger names below were verified against live
-- catalog queries (SHADOW-01 discipline), mirrored from 00000095/113/126/127
-- and re-asserted by test/repo/enterprise_owner_claim_pg_tests.erl.
SET lock_timeout = '5s';
SET statement_timeout = '15min';

-- ============================================================
-- Phase 1: owner_id nullable + claim status (D-1 / F-1.1, F-1.2)
-- ============================================================
ALTER TABLE organization ALTER COLUMN owner_id DROP NOT NULL;

ALTER TABLE organization ADD COLUMN IF NOT EXISTS owner_claim_status text NOT NULL DEFAULT 'claimed';
-- Re-runnable: only add the CHECK when the column was freshly added. After a
-- down+up cycle the column already exists with the constraint, so the DO block
-- guards both.
DO $$
BEGIN
    IF NOT EXISTS (
        SELECT 1 FROM pg_constraint
        WHERE conname = 'ck_organization_owner_claim_status'
          AND conrelid = 'organization'::regclass
    ) THEN
        ALTER TABLE organization ADD CONSTRAINT ck_organization_owner_claim_status
            CHECK (owner_claim_status = ANY (ARRAY['pending_claim'::text, 'claimed'::text]));
    END IF;
    IF NOT EXISTS (
        SELECT 1 FROM pg_constraint
        WHERE conname = 'ck_organization_claim_owner_pair'
          AND conrelid = 'organization'::regclass
    ) THEN
        ALTER TABLE organization ADD CONSTRAINT ck_organization_claim_owner_pair
            CHECK ((owner_claim_status = 'pending_claim') = (owner_id IS NULL));
    END IF;
END
$$;

COMMENT ON COLUMN organization.owner_id IS
    '机构 Owner 用户ID；策略 A（ADR-000-13）起可空：pending_claim 企业无 Owner，'
    '认领（claim）后写入并与 owner_claim_status=''claimed'' 同事务提交';
COMMENT ON COLUMN organization.owner_claim_status IS
    'Owner 认领状态: pending_claim 待认领（owner_id 必为 NULL，允许零 active owner）| '
    'claimed 已认领（恰好一个 active Human owner 且 = owner_id，语义与历史不变式逐字一致）';

-- ============================================================
-- Phase 2.5: 00000113 sync trigger domain split (D-2 / F-1.3 相关 guard)
--   trg_organization_owner_member_sync 逐行同步 owner 成员行；pending_claim
--   （owner_id IS NULL）时跳过——否则建 pending 企业会插入 user_id NULL 的
--   owner 成员行（23502）。claimed 域行为逐字不变。
-- ============================================================
CREATE OR REPLACE FUNCTION fn_organization_owner_member_sync() RETURNS trigger
    LANGUAGE plpgsql
    AS $$
BEGIN
    -- BE17 策略 A：待认领组织（owner_id IS NULL）不建 owner 成员行；
    -- 认领事务写 owner_id 时按原语义同步。
    IF NEW.owner_id IS NULL THEN
        RETURN NEW;
    END IF;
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
    'organization.owner_id 与 owner 成员行的逐行同步（00000113 原语义）；'
    'BE17 分域：pending_claim（owner_id IS NULL）跳过，不建成员行';

-- ============================================================
-- Phase 2: Owner invariant domain split (D-2 / F-1.3)
--   00000127 both deferred invariants: pending_claim orgs pass with zero
--   active owners; claimed-domain predicate is byte-for-byte the historical
--   one (exactly one active Human owner and = owner_id). The 00000113 BEFORE
--   guard needs no change: it only fires when organization.owner_id equals the
--   demoted row's user_id, and pending_claim orgs have owner_id IS NULL.
--   The org-side trigger additionally fires on owner_claim_status changes so
--   a claim (pending -> claimed) is validated at commit too.
-- ============================================================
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
        -- org 行删除：成员行随 FK CASCADE 一并消失，不存在 owner 不变量约束。
        RETURN NULL;
    END IF;
    v_org_id   := NEW.id;
    v_owner_id := NEW.owner_id;

    -- BE17 策略 A 分域：待认领企业放行「零 active owner」（owner_id 为 NULL 由
    -- ck_organization_claim_owner_pair 静态钉住）。
    IF NEW.owner_claim_status = 'pending_claim' THEN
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

    IF v_human_owner_count <> 1 THEN
        RAISE EXCEPTION
            'organization % 提交校验失败：必须恰好一个 active Human owner（实际 % 个）',
            v_org_id, v_human_owner_count
            USING ERRCODE = '23514',
                  CONSTRAINT = 'trg_organization_owner_invariant',
                  COLUMN = 'owner_id',
                  TABLE = 'organization';
    END IF;
    IF v_owner_id IS NULL OR v_owner_user_id <> v_owner_id THEN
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
    AFTER INSERT OR UPDATE OF owner_id, owner_claim_status ON organization
    DEFERRABLE INITIALLY DEFERRED
    FOR EACH ROW
    EXECUTE FUNCTION fn_organization_owner_invariant();

COMMENT ON TRIGGER trg_organization_owner_invariant ON organization IS
    '提交时校验：pending_claim 放行零 owner；claimed 域恰好一个 active Human owner 且 = owner_id'
    '（C04 SOURCE OF TRUTH 最终防线，BE17 按认领状态分域）';

CREATE OR REPLACE FUNCTION fn_organization_member_owner_invariant() RETURNS trigger
    LANGUAGE plpgsql
    AS $$
DECLARE
    v_org_id            bigint;
    v_owner_id          bigint;
    v_claim_status      text;
    v_human_owner_count integer;
    v_owner_user_id     bigint;
BEGIN
    IF TG_OP = 'DELETE' THEN
        v_org_id := OLD.organization_id;
    ELSE
        v_org_id := NEW.organization_id;
    END IF;

    SELECT o.owner_id, o.owner_claim_status INTO v_owner_id, v_claim_status
      FROM organization o
     WHERE o.id = v_org_id;
    IF v_owner_id IS NULL THEN
        -- organization 行已随本事务删除（CASCADE），整体消失，无需 owner 不变量。
        RETURN NULL;
    END IF;

    -- BE17 策略 A 分域：待认领组织的成员行变更不执行 owner 不变量（允许零 owner）。
    IF v_claim_status = 'pending_claim' THEN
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
    '提交时校验所属 organization 的 owner 不变量；pending_claim 组织放行零 owner，'
    'claimed 域语义与 00000127 逐字一致（C04 成员侧防线，BE17 分域）';

-- ============================================================
-- Phase 3: binding comment update (D-4 / F-2) — availability no longer
--   requires admin Owner confirmation; confirmed_owner_user_id stays as an
--   audit/governance field (ADR-000-13 items 1/7/8; ADR-000-14 F-2).
-- ============================================================
COMMENT ON TABLE enterprise_integration_org_binding IS
    'Third-party system to internal organization binding (ADR-02/03 as amended '
    'by ADR-000-13, PRD 3.2). External org ids are source-namespaced by the PK; '
    'availability for the auth chain = enabled AND not revoked AND organization '
    'pinned AND authorization_expires_at live (confirmed_owner_user_id is kept '
    'only as an optional governance/audit field). Strategy A first-sync '
    'bootstrap (BE17 F-3) creates bindings with organization_id pinned in the '
    'same transaction. Auth chain consumers: enterprise_internal_access_repo '
    'integration clauses (BE03/BE17).';
COMMENT ON COLUMN enterprise_integration_org_binding.confirmed_owner_user_id IS
    'Optional governance/audit attribution of an /api/adm Owner confirmation '
    '(ADR-000-13 item 8: binding and ownership are independent relations; '
    'NOT a precondition of binding availability since ADR-000-14 F-2). '
    'mirrors configured_by_adm_user_id for audit';

-- ============================================================
-- Phase 4: directory-source owner marker (D-6 / F-4 claim evidence)
--   The trusted claim evidence is the owner marker inside the synced
--   directory source data: claimant must map (via enterprise_source_person)
--   to the external identity marked here. NULL = no marker -> claims
--   fail closed.
-- ============================================================
ALTER TABLE enterprise_directory_organization_source
    ADD COLUMN IF NOT EXISTS owner_external_user_id text
        CHECK (
            owner_external_user_id IS NULL
            OR (
                length(owner_external_user_id) BETWEEN 1 AND 256
                AND owner_external_user_id !~ '[[:cntrl:]]'
            )
        );

COMMENT ON COLUMN enterprise_directory_organization_source.owner_external_user_id IS
    'Source-declared owner marker inside the directory version (BE17 F-4): '
    'the external identity an Owner claimant must map to (enterprise_source_person) '
    'for trusted claim evidence; NULL = no marker, claims fail closed';
