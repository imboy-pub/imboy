-- 00000321_enterprise_user_notice.up.sql (Post-P08: SEC-10b / SEC-13)
-- Durable, per-user enterprise notices delivered at login (additive contract).
SET lock_timeout = '5s';
SET statement_timeout = '5min';

CREATE TABLE public.enterprise_user_notice (
    id bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
    user_id bigint NOT NULL REFERENCES public."user" (id) ON DELETE CASCADE,
    organization_id bigint,
    kind text NOT NULL,
    title text NOT NULL,
    body text NOT NULL,
    detail jsonb NOT NULL DEFAULT '{}'::jsonb,
    created_at timestamptz NOT NULL DEFAULT clock_timestamp(),
    seen_at timestamptz,
    CONSTRAINT ck_eun_kind CHECK (
        kind IN ('enterprise_linked', 'existing_account_admin_granted', 'admin_approval_required')
    )
);

-- 未读投递只扫本 user 的少量行；已读保留用于审计追溯。
CREATE INDEX i_eun_unseen
    ON public.enterprise_user_notice (user_id, created_at DESC)
    WHERE seen_at IS NULL;

CREATE INDEX i_eun_user
    ON public.enterprise_user_notice (user_id, created_at DESC);

GRANT SELECT, INSERT, UPDATE ON public.enterprise_user_notice TO v5_app_runtime;
