CREATE TABLE public.workspace_journal_departure (
    workspace_id bigint NOT NULL,
    user_id bigint NOT NULL,
    joined_at timestamptz NOT NULL,
    operation_token text NOT NULL CHECK (octet_length(operation_token) BETWEEN 16 AND 128),
    targets jsonb NOT NULL CHECK (jsonb_typeof(targets)='array'),
    completed boolean NOT NULL DEFAULT false,
    PRIMARY KEY (workspace_id,user_id,joined_at),
    UNIQUE (operation_token)
);

ALTER TABLE public.workspace_journal_departure OWNER TO v5_fn_owner;
REVOKE ALL ON public.workspace_journal_departure FROM PUBLIC;
GRANT SELECT, INSERT ON public.workspace_journal_departure TO v5_app_runtime;
GRANT UPDATE (completed) ON public.workspace_journal_departure TO v5_app_runtime;
