CREATE TABLE public.organization_journal_departure (
    organization_id bigint NOT NULL,
    user_id bigint NOT NULL,
    joined_at timestamptz NOT NULL,
    operation_token text NOT NULL UNIQUE CHECK (octet_length(operation_token) BETWEEN 16 AND 128),
    targets jsonb NOT NULL CHECK (jsonb_typeof(targets) = 'array'),
    completed boolean NOT NULL DEFAULT false,
    PRIMARY KEY (organization_id, user_id, joined_at)
);

ALTER TABLE public.organization_journal_departure OWNER TO v5_fn_owner;
REVOKE ALL ON public.organization_journal_departure FROM PUBLIC;
GRANT SELECT, INSERT ON public.organization_journal_departure TO v5_app_runtime;
GRANT UPDATE (completed) ON public.organization_journal_departure TO v5_app_runtime;
