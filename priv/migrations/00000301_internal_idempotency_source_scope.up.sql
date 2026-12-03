-- BE12 (RUN IMBOY_APP_DECOUPLING_20261203_RUN01): idempotency scope
-- decoupled from application_id (ADR-08 REVISED, PRD §6.5/§7.8).
-- PK (organization_id, source_kind, source_id, idempotency_key):
--   * source_kind/source_id added and backfilled (source_kind='application',
--     source_id=application_id — the only writer before this migration);
--   * application_id stays (fk_eii_application preserved, MATCH SIMPLE when
--     non-null) but drops NOT NULL: only integration_system rows may have
--     NULL, pinned both ways by ck_eii_source_pair (nullable column alone is
--     NOT the decoupling — this is new-dimension columns + bidirectional
--     CHECK + PK swap, PRD §7.8);
--   * response snapshot semantics untouched (response_body/ck_eii_completion
--     from 00000144); digest-conflict and atomic reset semantics live in the
--     repo and only move their WHERE to the new four PK columns.
-- Idempotent/replayable: ADD COLUMN IF NOT EXISTS / IF EXISTS pairs.
-- erlang_migrate supplies the transaction; do not add BEGIN/COMMIT here.
SET lock_timeout = '5s';
SET statement_timeout = '15min';

-- 1) additive columns (idempotent)
ALTER TABLE enterprise_internal_idempotency
    ADD COLUMN IF NOT EXISTS source_kind text NOT NULL DEFAULT 'application'
    CHECK (source_kind IN ('application', 'integration_system'));
ALTER TABLE enterprise_internal_idempotency
    ADD COLUMN IF NOT EXISTS source_id bigint;

-- 2) backfill: only the App path wrote this table before BE12
UPDATE enterprise_internal_idempotency
SET source_id = application_id
WHERE source_id IS NULL AND source_kind = 'application';

-- 3) bidirectional domain-column pin (prevents the two facts from drifting)
ALTER TABLE enterprise_internal_idempotency
    DROP CONSTRAINT IF EXISTS ck_eii_source_pair;
ALTER TABLE enterprise_internal_idempotency
    ADD CONSTRAINT ck_eii_source_pair CHECK (
        (source_kind = 'application'
            AND application_id IS NOT NULL
            AND source_id IS NOT NULL AND source_id = application_id)
        OR (source_kind = 'integration_system'
            AND application_id IS NULL AND source_id IS NOT NULL AND source_id > 0)
    );

-- 4) PK swap (ADD/DROP paired, replay-safe)
ALTER TABLE enterprise_internal_idempotency
    DROP CONSTRAINT IF EXISTS pk_enterprise_internal_idempotency;
ALTER TABLE enterprise_internal_idempotency
    ADD CONSTRAINT pk_enterprise_internal_idempotency
    PRIMARY KEY (organization_id, source_kind, source_id, idempotency_key);

-- 5) application_id relaxes NOT NULL (only integration_system rows may be
--    NULL; ck_eii_source_pair pins the domain-column correspondence)
ALTER TABLE enterprise_internal_idempotency
    ALTER COLUMN application_id DROP NOT NULL;

COMMENT ON CONSTRAINT pk_enterprise_internal_idempotency
    ON enterprise_internal_idempotency IS
    '幂等作用域=(org, source_kind, source_id, key)（ADR-08：幂等作用域不再依赖'
    'Application ID，PRD §6.5；App 行 source_id==application_id 回填恒等）';
COMMENT ON COLUMN enterprise_internal_idempotency.source_kind IS
    '来源域：application（App credential，ib_int_）| integration_system（'
    '第三方系统，ibs_）；与 ck_eii_source_pair 双向钉死 domain-列对应';
COMMENT ON COLUMN enterprise_internal_idempotency.source_id IS
    '来源主体 ID：application 域=application_id（与 application_id 列恒等，'
    'ck_eii_source_pair）；integration_system 域=integration system id';
