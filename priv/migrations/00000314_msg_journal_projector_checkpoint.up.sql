-- Durable PostgreSQL-side checkpoint for at-least-once Journal projection.
-- Renumbered after migrations 00000297-00000312 were allocated by the
-- already-merged Application Integration release. The schema contract is
-- unchanged; only the globally unique migration version changes.
CREATE TABLE public.msg_journal_projector_checkpoint (
    consumer_id text NOT NULL CHECK (consumer_id <> ''),
    partition_key text NOT NULL CHECK (partition_key <> ''),
    last_partition_seq bigint NOT NULL DEFAULT 0 CHECK (last_partition_seq >= 0),
    updated_at timestamptz NOT NULL DEFAULT clock_timestamp(),
    PRIMARY KEY (consumer_id, partition_key)
);

COMMENT ON TABLE public.msg_journal_projector_checkpoint IS
    'PG transaction checkpoint for Journal projection; updated atomically with C2C staging projection and independent of device ACK cursors.';
COMMENT ON COLUMN public.msg_journal_projector_checkpoint.last_partition_seq IS
    'Highest contiguous Journal partition_seq committed to PostgreSQL by this consumer.';
ALTER TABLE public.msg_journal_projector_checkpoint OWNER TO v5_fn_owner;
REVOKE ALL ON public.msg_journal_projector_checkpoint FROM PUBLIC;
GRANT SELECT, INSERT, UPDATE ON public.msg_journal_projector_checkpoint TO v5_app_runtime;