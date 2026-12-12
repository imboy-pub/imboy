SET LOCAL lock_timeout = '5s';

-- Deliberately separate from the immutable CS audit row. Historical rows have
-- no trustworthy Journal position until the actual event is verified again.
CREATE TABLE public.cs_journal_message_position (
    organization_id bigint NOT NULL,
    workspace_id bigint NOT NULL,
    conversation_id bigint NOT NULL,
    session_id bigint NOT NULL,
    message_id bigint NOT NULL,
    cs_event_id bigint NOT NULL,
    partition_key text NOT NULL,
    partition_seq bigint NOT NULL,
    journal_event_id text NOT NULL,
    PRIMARY KEY (partition_key, partition_seq),
    UNIQUE (journal_event_id),
    UNIQUE (organization_id, workspace_id, message_id),
    UNIQUE (organization_id, workspace_id, conversation_id, session_id, partition_seq),
    FOREIGN KEY (organization_id, cs_event_id)
        REFERENCES public.customer_service_event (organization_id, id) ON DELETE RESTRICT,
    CHECK (organization_id > 0 AND workspace_id > 0 AND conversation_id > 0
        AND session_id > 0 AND message_id > 0 AND cs_event_id > 0 AND partition_seq > 0),
    CHECK (partition_key ~ '^fenced:[0-9A-F]{64}$'),
    CHECK (journal_event_id ~ '^fenced-event:[0-9A-F]{64}$')
);

COMMENT ON TABLE public.cs_journal_message_position IS
    'Verified CS WAL positions; canonical bodies and retention remain in enterprise_message.';

ALTER TABLE public.cs_journal_message_position OWNER TO v5_fn_owner;
REVOKE ALL ON public.cs_journal_message_position FROM PUBLIC;
GRANT SELECT, INSERT ON public.cs_journal_message_position TO v5_app_runtime;
