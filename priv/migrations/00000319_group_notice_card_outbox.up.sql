CREATE TABLE public.group_notice_card_outbox (
    notice_id bigint PRIMARY KEY REFERENCES public.group_notice(id) ON DELETE CASCADE,
    group_id bigint NOT NULL,
    publisher_id bigint NOT NULL,
    title text NOT NULL,
    body text NOT NULL,
    created_at timestamptz NOT NULL DEFAULT clock_timestamp(),
    delivered_at timestamptz
);

GRANT SELECT, INSERT, UPDATE ON public.group_notice_card_outbox TO v5_app_runtime;
