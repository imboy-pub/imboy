-- BE10 (RUN IMBOY_APP_DECOUPLING_20261203_RUN01): trusted identity assertion
-- exchange (PREP-12; ADR-09 + ADR-000-15 G-4/G-6).
--
-- Three tables:
--   * enterprise_internal_assertion_nonce — assertion jti replay slots.
--     Physically separate key space from request nonces
--     (enterprise_internal_request_nonce, migration 00000209/00000300):
--     "按用途/域分键" (DECISIONS.md ADR-09) — cross-purpose replay is
--     structurally impossible (独立表=互不可见).
--   * enterprise_sso_login_ticket — one-time exchange tickets carrying the
--     seven assertion elements (digest-only storage: ticket and jti are
--     stored as sha256 hex digests; plaintexts exist only in flight).
--   * enterprise_integration_sso_audience — per-system registered aud set.
--     Default-deny: an assertion aud must match a registered row (ADR-09).

CREATE TABLE public.enterprise_internal_assertion_nonce (
    key_locator text         NOT NULL,
    nonce       varchar(128) NOT NULL,
    expires_at  timestamptz  NOT NULL,
    PRIMARY KEY (key_locator, nonce)
);

CREATE INDEX idx_internal_assertion_nonce_expiry
    ON public.enterprise_internal_assertion_nonce (expires_at);

CREATE TABLE public.enterprise_sso_login_ticket (
    ticket_digest   text        PRIMARY KEY,
    organization_id bigint      NOT NULL REFERENCES organization(id) ON DELETE RESTRICT,
    integration_system_id bigint NOT NULL
        REFERENCES enterprise_integration_system(id) ON DELETE RESTRICT,
    key_locator     text        NOT NULL,
    ext_org         text        NOT NULL,
    ext_sub         text        NOT NULL,
    iat             bigint      NOT NULL,
    exp             bigint      NOT NULL,
    jti_digest      text        NOT NULL,
    aud             text        NOT NULL,
    code_challenge  text        NOT NULL
        CHECK (length(code_challenge) = 43),
    issued_at       timestamptz NOT NULL DEFAULT now(),
    expires_at      timestamptz NOT NULL,
    consumed_at     timestamptz
);

CREATE INDEX idx_sso_login_ticket_expiry
    ON public.enterprise_sso_login_ticket (expires_at);

CREATE TABLE public.enterprise_integration_sso_audience (
    integration_system_id bigint NOT NULL
        REFERENCES enterprise_integration_system(id) ON DELETE CASCADE,
    aud text NOT NULL CHECK (length(aud) BETWEEN 1 AND 128),
    PRIMARY KEY (integration_system_id, aud)
);
