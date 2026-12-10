CREATE TABLE public.c2g_device_receipt (
    group_id bigint NOT NULL,
    cutover_epoch bigint NOT NULL,
    user_id bigint NOT NULL,
    device_id varchar(256) NOT NULL,
    target_event_id varchar(256) NOT NULL,
    target_partition_seq bigint NOT NULL CHECK (target_partition_seq > 0),
    PRIMARY KEY (group_id, cutover_epoch, user_id, device_id, target_event_id)
);

ALTER TABLE public.c2g_device_receipt OWNER TO v5_fn_owner;
REVOKE ALL ON public.c2g_device_receipt FROM PUBLIC;
GRANT SELECT, INSERT ON public.c2g_device_receipt TO v5_app_runtime;
