SET lock_timeout = '5s';
SET statement_timeout = '15min';

CREATE TABLE public.enterprise_announcement_delivery (
    system_id bigint NOT NULL,
    organization_id bigint NOT NULL,
    announcement_id text NOT NULL CHECK (octet_length(announcement_id) BETWEEN 1 AND 128),
    target_type text NOT NULL CHECK (target_type IN ('group','channel','organization')),
    target_id bigint NOT NULL CHECK (target_id > 0),
    payload_digest bytea NOT NULL CHECK (octet_length(payload_digest) = 32),
    state text NOT NULL CHECK (state IN ('pending','succeeded','failed')),
    message_id bigint CHECK (message_id > 0),
    failure_code text CHECK (octet_length(failure_code) BETWEEN 1 AND 128),
    retryable boolean NOT NULL DEFAULT false,
    created_at timestamptz NOT NULL DEFAULT clock_timestamp(),
    finished_at timestamptz,
    PRIMARY KEY (system_id, organization_id, announcement_id, target_type, target_id),
    FOREIGN KEY (system_id, organization_id)
        REFERENCES public.enterprise_integration_org_binding (system_id, organization_id)
        ON DELETE RESTRICT,
    CHECK (target_type <> 'organization' OR target_id = organization_id),
    CHECK (
        (state = 'pending' AND message_id IS NULL AND failure_code IS NULL AND finished_at IS NULL AND NOT retryable)
        OR (state = 'succeeded' AND message_id IS NOT NULL AND failure_code IS NULL AND finished_at IS NOT NULL
            AND NOT retryable)
        OR (state = 'failed' AND message_id IS NULL AND failure_code IS NOT NULL AND finished_at IS NOT NULL)
    )
);

CREATE INDEX enterprise_announcement_delivery_organization_feed
    ON public.enterprise_announcement_delivery (organization_id, finished_at DESC, message_id DESC)
    WHERE target_type = 'organization' AND state = 'succeeded';

CREATE TABLE public.enterprise_organization_announcement (
    id bigint PRIMARY KEY CHECK (id > 0),
    organization_id bigint NOT NULL,
    system_id bigint NOT NULL,
    announcement_id text NOT NULL CHECK (octet_length(announcement_id) BETWEEN 1 AND 128),
    payload jsonb NOT NULL CHECK (jsonb_typeof(payload) = 'object'),
    important boolean NOT NULL,
    UNIQUE (organization_id, system_id, announcement_id),
    FOREIGN KEY (system_id, organization_id)
        REFERENCES public.enterprise_integration_org_binding (system_id, organization_id)
        ON DELETE RESTRICT
);
