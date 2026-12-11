CREATE TABLE public.c2g_action_journal (
    group_id bigint NOT NULL,
    partition_seq bigint NOT NULL CHECK (partition_seq > 0),
    event_id varchar(256) NOT NULL UNIQUE,
    cutover_epoch bigint NOT NULL,
    actor_id bigint NOT NULL,
    request_id varchar(40) NOT NULL,
    target_event_id varchar(256) NOT NULL,
    action_kind text NOT NULL CHECK (action_kind IN ('read', 'edit', 'revoke')),
    action_payload bytea NOT NULL,
    PRIMARY KEY (group_id, partition_seq)
);

ALTER TABLE public.c2g_action_journal OWNER TO v5_fn_owner;
REVOKE ALL ON public.c2g_action_journal FROM PUBLIC;
GRANT SELECT, INSERT ON public.c2g_action_journal TO v5_app_runtime;
