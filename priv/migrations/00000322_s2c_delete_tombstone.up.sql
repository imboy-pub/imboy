CREATE TABLE public.msg_s2c_delete_tombstone (
    conv_key text NOT NULL,
    msg_id text NOT NULL,
    conv_seq bigint NOT NULL CHECK (conv_seq > 0),
    hidden_for_uid bigint NOT NULL CHECK (hidden_for_uid >= 0),
    event_id text NOT NULL UNIQUE,
    PRIMARY KEY (conv_key, msg_id, conv_seq, hidden_for_uid)
);
COMMENT ON TABLE public.msg_s2c_delete_tombstone IS
    'Journal delete projection for history reads. Zero hidden_for_uid applies to every reader.';
ALTER TABLE public.msg_s2c_delete_tombstone OWNER TO v5_fn_owner;
REVOKE ALL ON public.msg_s2c_delete_tombstone FROM PUBLIC;
GRANT SELECT, INSERT ON public.msg_s2c_delete_tombstone TO v5_app_runtime;
