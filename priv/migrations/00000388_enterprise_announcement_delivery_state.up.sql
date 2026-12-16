SET lock_timeout = '5s';
SET statement_timeout = '15min';

CREATE TABLE public.enterprise_organization_announcement_read (
    message_id bigint NOT NULL REFERENCES public.enterprise_organization_announcement (id) ON DELETE CASCADE,
    user_id bigint NOT NULL REFERENCES public."user" (id) ON DELETE CASCADE,
    read_at timestamptz NOT NULL DEFAULT clock_timestamp(),
    PRIMARY KEY (message_id, user_id)
);

CREATE TABLE public.enterprise_organization_announcement_push (
    message_id bigint NOT NULL REFERENCES public.enterprise_organization_announcement (id) ON DELETE CASCADE,
    user_id bigint NOT NULL REFERENCES public."user" (id) ON DELETE CASCADE,
    state text NOT NULL DEFAULT 'pending'
        CHECK (state IN ('pending','dispatching','provider_accepted','skipped','unknown')),
    created_at timestamptz NOT NULL DEFAULT clock_timestamp(),
    attempted_at timestamptz,
    PRIMARY KEY (message_id, user_id)
);

CREATE INDEX enterprise_organization_announcement_push_pending
    ON public.enterprise_organization_announcement_push (created_at, message_id, user_id)
    WHERE state = 'pending';

CREATE INDEX enterprise_organization_announcement_push_dispatching
    ON public.enterprise_organization_announcement_push (attempted_at)
    WHERE state = 'dispatching';
