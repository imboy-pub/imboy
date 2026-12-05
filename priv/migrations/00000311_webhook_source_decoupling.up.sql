-- BE11 (RUN IMBOY_APP_DECOUPLING_20261203_RUN01): webhook source decoupling
-- (ADR-08 REVISED per R1 + PREP-15 §0/PREP-25 §C.2 冻结批注).
--
-- Single migration (A0 freeze C.2 差点 1: BE11 carries its own migration;
-- the PREP-15 F-3 "hand the DDL hole to BE04" disposition is void — BE04
-- closed with 303-305 without a webhook table).
--
-- Two structural pieces:
--   * enterprise_webhook_config — per-(system, org) webhook configuration for
--     the integration_system source leg (ADR-02 范式 mirrored: hard FK to the
--     source entity, org-scoped, CAS configuration_version). The signing
--     secret is an INDEPENDENT AEAD ciphertext here — never derived from the
--     inbound access key or application_key (ADR-08 R1: the App-leg
--     bot_username(application_key) derivation at enterprise_webhook_logic
--     configure_principal is the violation this table structurally eliminates
--     for the system leg; the App leg itself is untouched, ADR-10).
--   * bot_delivery gains the system-side ownership column. Ownership rule
--     mirrors the origin-table pattern: at most one of
--     (ewh_owner_application_id, ewh_owner_integration_system_id) may be
--     non-NULL (ck_bwd_owner_exclusive), and every enterprise-attributed row
--     (ewh_owner_organization_id IS NOT NULL) must carry exactly one of them
--     (ck_bwd_owner_owned). Personal-bot-domain rows (all three NULL) stay
--     legal — the enterprise/bot domains physically share this table.

SET lock_timeout = '5s';
SET statement_timeout = '15min';

CREATE TABLE enterprise_webhook_config (
    id bigint PRIMARY KEY,
    organization_id bigint NOT NULL
        REFERENCES organization(id) ON DELETE RESTRICT,
    integration_system_id bigint NOT NULL
        REFERENCES enterprise_integration_system(id) ON DELETE RESTRICT,
    url text NOT NULL CHECK (length(url) BETWEEN 1 AND 2048),
    events jsonb NOT NULL,
    status smallint NOT NULL DEFAULT 1 CHECK (status IN (0, 1)),
    signing_secret_enc bytea NOT NULL,
    endpoint_generation bigint NOT NULL DEFAULT 0
        CHECK (endpoint_generation >= 0),
    configuration_version bigint NOT NULL DEFAULT 1
        CHECK (configuration_version > 0),
    last_rotated_at timestamptz,
    deleted_at timestamptz,
    created_at timestamptz NOT NULL DEFAULT now(),
    updated_at timestamptz NOT NULL DEFAULT now()
);

-- per (system, org) granularity (PREP-15 F-6: PRD §3.12 subscribe-by-org
-- semantics). Soft-deleted rows (deleted_at set) vacate the pair so a
-- rebuild creates a fresh live row while the archived ledger row stays
-- attributable (GI-21 soft-delete semantics).
CREATE UNIQUE INDEX uq_ewc_live_pair
    ON enterprise_webhook_config (organization_id, integration_system_id)
    WHERE deleted_at IS NULL;

CREATE INDEX i_ewc_system ON enterprise_webhook_config (integration_system_id);

ALTER TABLE bot_delivery
    ADD COLUMN ewh_owner_integration_system_id bigint
        REFERENCES enterprise_integration_system(id) ON DELETE RESTRICT;

ALTER TABLE bot_delivery
    ADD CONSTRAINT ck_bwd_owner_exclusive CHECK (
        ewh_owner_application_id IS NULL
        OR ewh_owner_integration_system_id IS NULL
    );

ALTER TABLE bot_delivery
    ADD CONSTRAINT ck_bwd_owner_owned CHECK (
        ewh_owner_organization_id IS NULL
        OR ewh_owner_application_id IS NOT NULL
        OR ewh_owner_integration_system_id IS NOT NULL
    );

-- 约束替换（00000140 ck_emo_sender_kind / 307 先例）：141 的
-- ck_ewh_delivery_owner_pair 钉死 (org IS NULL) = (app IS NULL)——system 腿
-- 行（org+system 非空、app NULL）被其阻断。三约束联合承载等价+扩展语义：
-- exclusive（至多一）+ owned（企业行必有 owner）+ org_anchor（owner 行必
-- 有 org；bot 域行三列全 NULL 语义保持）。
ALTER TABLE bot_delivery DROP CONSTRAINT ck_ewh_delivery_owner_pair;

ALTER TABLE bot_delivery
    ADD CONSTRAINT ck_bwd_owner_org_anchor CHECK (
        (ewh_owner_application_id IS NOT NULL
         OR ewh_owner_integration_system_id IS NOT NULL)
        = (ewh_owner_organization_id IS NOT NULL)
    );

CREATE INDEX i_bwd_owner_system
    ON bot_delivery (ewh_owner_organization_id, ewh_owner_integration_system_id)
    WHERE ewh_owner_organization_id IS NOT NULL
      AND ewh_owner_integration_system_id IS NOT NULL;

COMMENT ON TABLE enterprise_webhook_config IS
    'Integration-system source-leg webhook configuration (BE11, ADR-08). '
    'App-leg configuration stays on the bot row carrier, byte-identical '
    '(ADR-10 dual-read single-write: ownership decisions read both carriers, '
    'writes land on the owning leg only).';
COMMENT ON COLUMN enterprise_webhook_config.signing_secret_enc IS
    'Independent AEAD ciphertext of the whsec_ signing secret. NEVER derived '
    'from the inbound access key or application_key (ADR-08 R1).';
