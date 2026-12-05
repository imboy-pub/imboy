-- BE01 (RUN IMBOY_APP_DECOUPLING_20261203_RUN01): third-party integration
-- system identity (ADR-01/ADR-02, PRD §3.2). Platform-level entity: org
-- attribution lives in the binding layer (00000299, BE02), NOT here — this is
-- the structural difference from enterprise_application.organization_id
-- (00000174) that lets one system bind many organizations and many systems
-- bind one organization independently.
-- erlang_migrate supplies the transaction; do not add BEGIN/COMMIT here.
SET lock_timeout = '5s';
SET statement_timeout = '15min';

CREATE TABLE enterprise_integration_system (
    id bigint PRIMARY KEY,
    name text NOT NULL
        CHECK (length(name) BETWEEN 1 AND 128)
        CHECK (name ~ '^[a-z0-9][a-z0-9_-]*$'),
    display_name text NOT NULL CHECK (length(display_name) BETWEEN 1 AND 256),
    status text NOT NULL DEFAULT 'draft'
        CHECK (status IN ('draft', 'active', 'disabled', 'archived')),
    configuration_version bigint NOT NULL DEFAULT 1 CHECK (configuration_version > 0),
    created_by_adm_user_id bigint REFERENCES adm_user(id) ON DELETE RESTRICT,
    created_at timestamptz NOT NULL DEFAULT now(),
    updated_at timestamptz NOT NULL DEFAULT now(),
    CONSTRAINT uq_eis_name UNIQUE (name)
);

CREATE INDEX i_eis_status ON enterprise_integration_system (status, created_at DESC);

COMMENT ON TABLE enterprise_integration_system IS
    'Third-party integration system identity (API Access Key host; PRD 3.2). '
    'Physically separate from enterprise_application (ADR-01); the admin '
    'governance surface is /api/adm/enterprise/integration/systems (BE01).';
COMMENT ON COLUMN enterprise_integration_system.name IS
    'Machine name, 1..128 chars of [a-z0-9][a-z0-9_-]*; globally unique (uq_eis_name)';
COMMENT ON COLUMN enterprise_integration_system.display_name IS
    'Human-facing display name shown in admin UI and (later) system-sender messages';
COMMENT ON COLUMN enterprise_integration_system.status IS
    'draft/active/disabled/archived; only active passes the internal auth gate '
    '(mirrors enterprise_internal_auth check_application semantics; App domain statuses per contracts.ts APPLICATION_STATUSES)';
COMMENT ON COLUMN enterprise_integration_system.configuration_version IS
    'CAS optimistic-lock version; admin governance writes must carry expected_version';
COMMENT ON COLUMN enterprise_integration_system.created_by_adm_user_id IS
    'Admin actor who created the system; platform admins are not tenant users so '
    'attribution is kept on the row plus enterprise_audit_event detail';
