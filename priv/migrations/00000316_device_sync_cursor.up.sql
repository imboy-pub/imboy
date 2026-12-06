-- PG projection of Journal device ACK events (M08 / C-04 方案A 冻结稿 §5).
-- Renumbered after migrations 00000297-00000312 were allocated by the
-- already-merged Application Integration release. The schema contract is
-- unchanged; only the globally unique migration version changes.
--
-- Read model of the `devack:{uid}:{did}` Journal partition stream: one row per
-- device cursor key, advanced by the projector's monotonic CAS UPSERT. This
-- table is NOT a projector checkpoint (ADR-4): it is the authoritative acked
-- device sync cursor, rebuilt deterministically by folding the devack
-- partition (rebuild = checkpoint zero + truncate + full re-projection).
CREATE TABLE public.device_sync_cursor (
    env           text        NOT NULL DEFAULT 'pro',
    uid           bigint      NOT NULL,
    did           varchar(40) NOT NULL,
    partition_key text        NOT NULL,
    acked_seq     bigint      NOT NULL DEFAULT 0 CHECK (acked_seq >= 0),
    last_event_id text        NOT NULL DEFAULT '',
    protocol_version integer  NOT NULL DEFAULT 1,
    updated_at    timestamptz NOT NULL DEFAULT clock_timestamp(),
    PRIMARY KEY (env, uid, did, partition_key)
);

COMMENT ON TABLE public.device_sync_cursor IS
    'Device sync cursor (L4 acked_seq) projected from Journal sync.device_ack.v1 events; CAS-monotonic per (env,uid,did,partition_key).';
COMMENT ON COLUMN public.device_sync_cursor.acked_seq IS
    'Highest applied_seq durably acknowledged by this device for this cursor key; never decreases (projection CAS).';
COMMENT ON COLUMN public.device_sync_cursor.last_event_id IS
    'Client correlation id (last_event_id) carried by the accepted device ACK event.';
ALTER TABLE public.device_sync_cursor OWNER TO v5_fn_owner;
REVOKE ALL ON public.device_sync_cursor FROM PUBLIC;
GRANT SELECT, INSERT, UPDATE ON public.device_sync_cursor TO v5_app_runtime;
