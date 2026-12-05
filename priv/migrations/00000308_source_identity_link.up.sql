-- BE05 (RUN IMBOY_APP_DECOUPLING_20261203_RUN01): FP-05-2 Human confirmation
-- flow — cross-source trusted association minimal record table (ADR-000-15:
-- adm-aggregated endpoint plane; ADR-03 red line: confirmation actions are
-- never exposed or triggered via /api/internal HMAC).
--
-- Semantic invariants (freeze FP-05-2/FP-05-3):
--   * one confirmation per pair: repeat submission of the same pair is
--     idempotent (returns the existing confirmed link);
--   * one-way: after revoke the same pair can NEVER be re-confirmed in its
--     original form — rebuild requires a brand-new double-sided confirmation
--     with fresh audit — enforced by uq_esil_pair spanning confirmed AND
--     revoked rows;
--   * canonical pair ordering (left < right on (system_id, external_user_id))
--     makes (A,B) and (B,A) the same pair;
--   * cross-source only (same-source mappings are per-source rows; linking
--     them adds nothing — ck_esil_canonical forces strict system ordering);
--   * this table is a GOVERNANCE RECORD ONLY: resolve/bind paths never read
--     it — identity mappings stay per-source and unmerged (ADR-04, NEG-11:
--     same external id in two sources remains two independent mappings).

CREATE TABLE enterprise_source_identity_link (
    id bigint PRIMARY KEY,
    organization_id bigint NOT NULL REFERENCES organization(id) ON DELETE RESTRICT,
    left_integration_system_id bigint NOT NULL
        REFERENCES enterprise_integration_system(id) ON DELETE RESTRICT,
    left_external_user_id text NOT NULL
        CHECK (length(left_external_user_id) BETWEEN 1 AND 256),
    left_external_identity_id bigint NOT NULL
        REFERENCES enterprise_external_identity(id) ON DELETE RESTRICT,
    right_integration_system_id bigint NOT NULL
        REFERENCES enterprise_integration_system(id) ON DELETE RESTRICT,
    right_external_user_id text NOT NULL
        CHECK (length(right_external_user_id) BETWEEN 1 AND 256),
    right_external_identity_id bigint NOT NULL
        REFERENCES enterprise_external_identity(id) ON DELETE RESTRICT,
    status text NOT NULL DEFAULT 'confirmed'
        CHECK (status IN ('confirmed', 'revoked')),
    confirmed_by_adm_user_id bigint REFERENCES adm_user(id) ON DELETE RESTRICT,
    revoked_by_adm_user_id bigint REFERENCES adm_user(id) ON DELETE RESTRICT,
    created_at timestamptz NOT NULL DEFAULT now(),
    updated_at timestamptz NOT NULL DEFAULT now(),
    CONSTRAINT ck_esil_canonical CHECK (
        left_integration_system_id < right_integration_system_id),
    CONSTRAINT uq_esil_pair UNIQUE (
        organization_id,
        left_integration_system_id, left_external_user_id,
        right_integration_system_id, right_external_user_id)
);

CREATE INDEX i_esil_org_status
    ON enterprise_source_identity_link (organization_id, status, created_at DESC);

COMMENT ON TABLE enterprise_source_identity_link IS
    'Cross-source trusted external-identity association record (FP-05-2). '
    'Governance/audit evidence only — never read by resolve/bind paths; '
    'identity mappings remain per-source and unmerged (ADR-04/NEG-11). '
    'Confirmation is adm-session-only (ADR-03/ADR-000-15); internal HMAC '
    'endpoints can neither confirm nor revoke.';
