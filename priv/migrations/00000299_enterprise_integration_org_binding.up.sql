-- BE03 (RUN IMBOY_APP_DECOUPLING_20261203_RUN01): third-party integration
-- organization binding (ADR-02/ADR-03, PRD §3.2; SD-01 + REV-SD01).
--
-- NOTE ON CARD OWNERSHIP (execution-order adaptation, PLAN §8.3): the ibs_
-- authentication chain closed loop (BE03) resolves X-Imboy-Organization
-- through this table, so the table must exist for the auth chain and its
-- focused EUnit. BE02 consumes it for the binding lifecycle endpoints
-- (initiation/confirm/reject/enable/expire/list); any additional schema
-- BE02 needs takes the next free number after a fresh re-check.
--
-- Key properties:
--   * PK (system_id, external_organization_id): the external org id is
--     interpreted ONLY together with the source system identity (PRD §3.3,
--     SD-01). Systems live in independent external namespaces; the same
--     external string under another system is a different binding slot.
--   * organization_id is nullable: a pending row (created by the system-side
--     initiation endpoint, ADR-03) has no internal org yet. The internal org
--     is pinned exclusively by the /api/adm confirmation flow (ADR-03: no
--     /api/internal HMAC endpoint may confirm).
--   * uq binding slot per (system, internal org) with explicit NULLS DISTINCT:
--     pending rows (organization_id NULL) do not occupy the uniqueness slot
--     (BE02 brief §B); one system holds at most one confirmed binding per
--     internal org, while many systems may bind the same org independently
--     (per-source one row; global org uniqueness stays with the directory
--     source generalization, BE04).
--   * Binding hangs off the SYSTEM, never the access key (PRD §3.2): key
--     rotation/revocation never touches bindings (FK is integration_system_id
--     only; there is no key column here at all).
--   * First binding requires trusted Owner confirmation (ADR-03): a binding
--     is only usable by the auth chain when enabled AND
--     confirmed_owner_user_id IS NOT NULL; external ids/names alone never
--     grant authority.
-- erlang_migrate supplies the transaction; do not add BEGIN/COMMIT here.
SET lock_timeout = '5s';
SET statement_timeout = '15min';

CREATE TABLE enterprise_integration_org_binding (
    system_id bigint NOT NULL
        REFERENCES enterprise_integration_system(id) ON DELETE RESTRICT,
    external_organization_id text NOT NULL
        CHECK (length(external_organization_id) BETWEEN 1 AND 255)
        CHECK (external_organization_id !~ '[[:cntrl:]]'),
    organization_id bigint
        REFERENCES organization(id) ON DELETE RESTRICT,
    enabled boolean NOT NULL DEFAULT false,
    authorization_expires_at timestamptz,
    confirmed_owner_user_id bigint REFERENCES "user"(id) ON DELETE RESTRICT,
    confirmed_at timestamptz,
    configured_by_adm_user_id bigint REFERENCES adm_user(id) ON DELETE RESTRICT,
    created_at timestamptz NOT NULL DEFAULT now(),
    updated_at timestamptz NOT NULL DEFAULT now(),
    CONSTRAINT pk_eiob PRIMARY KEY (system_id, external_organization_id),
    CONSTRAINT uq_eiob_system_org UNIQUE NULLS DISTINCT (system_id, organization_id),
    CONSTRAINT ck_eiob_confirmed_pair CHECK (
        (confirmed_owner_user_id IS NULL) = (confirmed_at IS NULL)
    ),
    CONSTRAINT ck_eiob_confirmed_requires_org CHECK (
        (confirmed_owner_user_id IS NULL) OR (organization_id IS NOT NULL)
    )
);

CREATE INDEX i_eiob_org ON enterprise_integration_org_binding (organization_id)
    WHERE organization_id IS NOT NULL;

COMMENT ON TABLE enterprise_integration_org_binding IS
    'Third-party system to internal organization binding (ADR-02/03, PRD 3.2). '
    'External org ids are source-namespaced by the PK; authority requires admin '
    'Owner confirmation (confirmed_owner_user_id) plus enabled and a live '
    'authorization_expires_at. Auth chain consumers: '
    'enterprise_internal_access_repo integration clauses (BE03).';
COMMENT ON COLUMN enterprise_integration_org_binding.external_organization_id IS
    'Source-side external organization id (SD-01: X-Imboy-Organization value '
    'domain for the ibs_ domain); 1..255 bytes, no control characters '
    '(REV-SD01 iv); interpreted only together with system_id';
COMMENT ON COLUMN enterprise_integration_org_binding.organization_id IS
    'Internal organization pinned by the /api/adm Owner confirmation flow; '
    'NULL while pending. uq_eiob_system_org NULLS DISTINCT keeps pending rows '
    'off the uniqueness slot';
COMMENT ON COLUMN enterprise_integration_org_binding.enabled IS
    'Admin enable/disable switch; the auth boundary requires enabled=true';
COMMENT ON COLUMN enterprise_integration_org_binding.authorization_expires_at IS
    'Optional authorization end; NULL = no fixed end; expired bindings fail '
    'closed at the auth boundary';
COMMENT ON COLUMN enterprise_integration_org_binding.confirmed_owner_user_id IS
    'Trusted Owner/Admin who confirmed the binding via /api/adm only '
    '(ADR-03 / R1 §3: no /api/internal HMAC endpoint may write this column); '
    'confirmation audit attribution mirrors configured_by_adm_user_id';
COMMENT ON COLUMN enterprise_integration_org_binding.configured_by_adm_user_id IS
    'Admin actor of the latest governance write (confirm/reject/enable/expire)';
