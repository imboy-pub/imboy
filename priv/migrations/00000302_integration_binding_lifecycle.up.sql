SET lock_timeout = '5s';
SET statement_timeout = '15min';

ALTER TABLE enterprise_integration_org_binding
    ADD COLUMN configuration_version bigint NOT NULL DEFAULT 1
        CHECK (configuration_version > 0),
    ADD COLUMN revoked_at timestamptz,
    ADD CONSTRAINT ck_eiob_revoked_disabled CHECK (revoked_at IS NULL OR NOT enabled);

-- INT-51 runs before any internal organization is known. Replay scope follows
-- the authenticated system and survives key rotation with no placeholder org.
CREATE TABLE enterprise_integration_binding_replay (
    system_id bigint NOT NULL REFERENCES enterprise_integration_system(id) ON DELETE CASCADE,
    idempotency_key text NOT NULL CHECK (length(idempotency_key) BETWEEN 1 AND 128),
    request_digest text NOT NULL CHECK (request_digest ~ '^[0-9a-f]{64}$'),
    response_body text,
    expires_at timestamptz NOT NULL,
    PRIMARY KEY (system_id, idempotency_key)
);
CREATE INDEX i_eibr_expires_at ON enterprise_integration_binding_replay (expires_at);
