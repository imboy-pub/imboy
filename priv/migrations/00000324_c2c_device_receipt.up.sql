CREATE TABLE public.c2c_device_receipt (
    tenant_id bytea NOT NULL CHECK (octet_length(tenant_id) BETWEEN 1 AND 128),
    user_id bigint NOT NULL CHECK (user_id > 0),
    device_id bytea NOT NULL CHECK (octet_length(device_id) BETWEEN 1 AND 256),
    target_event_id bytea NOT NULL CHECK (octet_length(target_event_id) BETWEEN 1 AND 256),
    PRIMARY KEY (tenant_id, user_id, device_id, target_event_id)
);

ALTER TABLE public.c2c_device_receipt OWNER TO v5_fn_owner;
REVOKE ALL ON public.c2c_device_receipt FROM PUBLIC;
GRANT SELECT, INSERT ON public.c2c_device_receipt TO v5_app_runtime;
