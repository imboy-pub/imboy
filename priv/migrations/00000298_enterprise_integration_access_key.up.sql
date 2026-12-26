-- BE01 (RUN IMBOY_APP_DECOUPLING_20261203_RUN01): third-party integration
-- access keys (API Access Key, PRD §3.2/§6.1; ADR-01).
--
-- Secret storage is AEAD-encrypted (signing_secret_enc), the exact
-- enterprise_application_credential pattern: HMAC-SHA256 verification is a
-- symmetric operation, so the server must recover the plaintext secret to
-- recompute signatures — a digest-only column is cryptographically impossible
-- (R1 §1.1 rebuttal adopted into REVISED ADR-01). No plaintext secret exists
-- in the database; plaintext appears exactly once in the issue/rotate HTTP
-- response (secret_once contract).
-- secret_sha256 is an OPTIONAL audit digest only and never participates in
-- verification.
-- credential_prefix is the global auth dispatch locator: systems use `ibs_`.
-- (History note: the retired application credential domain was removed later;
--   this migration predates the single-domain cutover and routed only the
--   integration_system domain here.)
-- erlang_migrate supplies the transaction; do not add BEGIN/COMMIT here.
SET lock_timeout = '5s';
SET statement_timeout = '15min';

CREATE TABLE enterprise_integration_access_key (
    id bigint PRIMARY KEY,
    integration_system_id bigint NOT NULL
        REFERENCES enterprise_integration_system(id) ON DELETE RESTRICT,
    credential_prefix text NOT NULL
        CHECK (credential_prefix ~ '^ibs_[0-9]+$'),
    status text NOT NULL DEFAULT 'active'
        CHECK (status IN ('active', 'revoked', 'expired')),
    expires_at timestamptz,
    last_used_at timestamptz,
    revoked_at timestamptz,
    secret_sha256 text CHECK (secret_sha256 ~ '^[0-9a-f]{64}$'),
    signing_secret_enc bytea NOT NULL,
    created_by_adm_user_id bigint REFERENCES adm_user(id) ON DELETE RESTRICT,
    created_at timestamptz NOT NULL DEFAULT now(),
    CONSTRAINT uq_eiak_prefix UNIQUE (credential_prefix),
    CONSTRAINT ck_eiak_revoked_at CHECK (
        (status = 'revoked') = (revoked_at IS NOT NULL)
    )
);

CREATE INDEX i_eiak_system ON enterprise_integration_access_key (integration_system_id, status);

COMMENT ON TABLE enterprise_integration_access_key IS
    'Third-party integration access keys (API Access Key; PRD 3.2/6.1). '
    'credential_prefix is the global auth dispatch key (ibs_ domain, ADR-01); '
    'one system may hold several active keys to overlap rotation windows.';
COMMENT ON COLUMN enterprise_integration_access_key.credential_prefix IS
    'Access Key ID locator, globally unique, shaped ibs_<id>; auth routes this '
    'domain to the integration_system credential chain';
COMMENT ON COLUMN enterprise_integration_access_key.signing_secret_enc IS
    'AEAD-encrypted API Secret (enterprise_application_credential pattern); '
    'HMAC-SHA256 verification requires a recoverable secret, so digest-only '
    'storage is not possible; no plaintext ever rests in the database';
COMMENT ON COLUMN enterprise_integration_access_key.secret_sha256 IS
    'Audit digest only (rotation/revocation trail); never used for verification';
COMMENT ON COLUMN enterprise_integration_access_key.status IS
    'active/revoked/expired; revoked is terminal with revoked_at pinned by '
    'ck_eiak_revoked_at; expiry is judged at authentication time (fail-closed)';
COMMENT ON COLUMN enterprise_integration_access_key.expires_at IS
    'Optional validity end; NULL = no fixed end; expired keys fail closed at auth';
COMMENT ON COLUMN enterprise_integration_access_key.created_by_adm_user_id IS
    'Admin actor who issued/rotated this key; audit events carry the same '
    'attribution on enterprise_audit_event';
