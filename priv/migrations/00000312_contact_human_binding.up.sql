-- BE13 (RUN IMBOY_APP_DECOUPLING_20261203_RUN01): visitor-to-human secure
-- linkage (FROZEN ADR-06 + R1: Contact→Human binding uniqueness enforced at
-- the DB layer; binding_retired one-way semantics carried over from 00000176).
-- PREP-08 §D blueprint. erlang_migrate supplies the transaction; do not add
-- BEGIN/COMMIT here.
--
-- Eight DB-layer constraints (unique 2 + partial-unique 2 + CHECK 2 + FK 2 +
-- trigger guard 1) + one asymmetric slot rule: the (org, contact) slot is
-- permanently retired once unbound, while the Human side may re-link via a
-- NEW contact (ADR-04 rehire symmetry). History rows are never rewritten:
-- the upgrade transaction is insert-only (2 INSERTs), so continuity = no
-- UPDATE/DELETE anywhere (PREP-08 §E).

SET lock_timeout = '5s';
SET statement_timeout = '15min';

CREATE TABLE enterprise_contact_human_binding (
    id              bigint    NOT NULL,
    organization_id bigint    NOT NULL,
    contact_id      bigint    NOT NULL,
    user_id         bigint,                                   -- NULL 仅来自 user FK 删除动作（fk SET NULL + 触发器强制退役）
    binding_retired boolean   NOT NULL DEFAULT false,
    retired_at      timestamptz,
    retired_reason  text      CHECK (retired_reason IS NULL OR retired_reason <> ''),
    created_at      timestamptz NOT NULL DEFAULT CURRENT_TIMESTAMP,
    updated_at      timestamptz NOT NULL DEFAULT CURRENT_TIMESTAMP,
    CONSTRAINT pk_echb PRIMARY KEY (id),
    -- [约束 1] (org, contact, Human) 三元组全局唯一：幂等真源 + retired 对永不可重绑
    CONSTRAINT uq_echb_org_contact_user UNIQUE (organization_id, contact_id, user_id),
    -- [约束 2] retired 单向一致性（双向钉死，镜像 00000176:16 强度）
    CONSTRAINT ck_echb_retired_consistency CHECK (binding_retired = (retired_at IS NOT NULL)),
    -- [约束 2b] user_id 置 NULL 仅可能是 FK 删除退役路径（触发器同时强制 retired）
    CONSTRAINT ck_echb_user_null_retired CHECK ((user_id IS NOT NULL) OR binding_retired),
    -- [约束 3] 复合 FK 同语句租户裁决（00000125:149-151 范式）：跨 org 的
    -- contact 物理插不进
    CONSTRAINT fk_echb_contact FOREIGN KEY (organization_id, contact_id)
        REFERENCES enterprise_contact (organization_id, id) ON DELETE RESTRICT,
    -- [约束 4] 仅 user FK 删除动作可退役关联（00000176:47-52 语义），禁 CASCADE
    CONSTRAINT fk_echb_user FOREIGN KEY (user_id)
        REFERENCES "user" (id) ON DELETE SET NULL
);

-- [约束 5] 一个 contact 同一时刻至多一个 active Human（并发双升级裁决点）
CREATE UNIQUE INDEX uq_echb_org_contact_active
    ON enterprise_contact_human_binding (organization_id, contact_id)
    WHERE NOT binding_retired;

-- [约束 6] 一个 Human 在同一 org 同一时刻至多一个 active contact
-- （一客多号 DB 层拒绝，PRD §3.9-7 / ADR-06）
CREATE UNIQUE INDEX uq_echb_org_user_active
    ON enterprise_contact_human_binding (organization_id, user_id)
    WHERE NOT binding_retired AND user_id IS NOT NULL;

CREATE INDEX i_echb_org_user ON enterprise_contact_human_binding
    USING btree (organization_id, user_id);

-- [约束 7/8] 触发器守卫（fn + trg，镜像 00000176:31-68 现行强度）：
--   1. 键不可变（(org, contact, user) UPDATE 改变即 23514）
--   2. retired 行冻结（含不可 un-retire）
--   3. retired (org, contact) 槽位 INSERT 复用即 23514（解绑后 Human 关联
--      能力永久关闭；Human 侧可经新 contact 全新关联——刻意不对称）
--   4. user_id 置 NULL 仅允许 FK 删除路径，同语句强制退役
CREATE OR REPLACE FUNCTION fn_echb_guard() RETURNS trigger AS $echb_guard$
BEGIN
    IF TG_OP = 'UPDATE' THEN
        IF NEW.organization_id <> OLD.organization_id
           OR NEW.contact_id <> OLD.contact_id
           OR NEW.user_id IS DISTINCT FROM OLD.user_id THEN
            IF OLD.user_id IS NOT NULL AND NEW.user_id IS NULL THEN
                -- FK ON DELETE SET NULL 路径：同语句强制退役（真实 user 删除）
                NEW.binding_retired := true;
                NEW.retired_at := now();
                NEW.retired_reason := 'user_deleted';
            ELSE
                RAISE EXCEPTION
                    'echb binding keys are immutable'
                    USING ERRCODE = '23514';
            END IF;
        END IF;
        IF OLD.binding_retired THEN
            RAISE EXCEPTION
                'retired contact binding cannot be reused'
                USING ERRCODE = '23514';
        END IF;
    END IF;

    IF TG_OP = 'INSERT' THEN
        IF NEW.user_id IS NULL THEN
            RAISE EXCEPTION
                'echb binding requires an active human user'
                USING ERRCODE = '23514';
        END IF;
        IF EXISTS (
            SELECT 1 FROM enterprise_contact_human_binding b
             WHERE b.organization_id = NEW.organization_id
               AND b.contact_id = NEW.contact_id
               AND b.binding_retired
        ) THEN
            RAISE EXCEPTION
                'retired contact binding slot cannot be reused'
                USING ERRCODE = '23514';
        END IF;
    END IF;

    RETURN NEW;
END;
$echb_guard$ LANGUAGE plpgsql;

CREATE TRIGGER trg_echb_guard
    BEFORE INSERT OR UPDATE ON enterprise_contact_human_binding
    FOR EACH ROW EXECUTE FUNCTION fn_echb_guard();

COMMENT ON TABLE enterprise_contact_human_binding IS
    'Visitor→Human secure linkage ledger (BE13, ADR-06). Insert-only: the '
    'upgrade transaction never UPDATEs/DELETEs history (contact/session/'
    'message/asset/rating rows untouched — continuity = no rewrite, no copy). '
    'Slot asymmetry: (org, contact) permanently retired after unbind; the '
    'Human may re-link via a NEW contact.';
COMMENT ON COLUMN enterprise_contact_human_binding.binding_retired IS
    'One-way retire (00000176 semantics): set by unbind endpoint (OPEN-3, out '
    'of BE13 scope) or forced by user FK deletion; never un-set.';
