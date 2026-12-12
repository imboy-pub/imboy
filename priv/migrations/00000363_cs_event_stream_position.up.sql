SET LOCAL lock_timeout = '5s';
SET LOCAL statement_timeout = '15min';

LOCK TABLE public.customer_service_event IN ACCESS EXCLUSIVE MODE;
ALTER TABLE public.customer_service_event ADD COLUMN stream_pos bigint;
ALTER TABLE public.customer_service_event DISABLE TRIGGER trg_customer_service_event_append_only;
UPDATE public.customer_service_event SET stream_pos = id;
ALTER TABLE public.customer_service_event ENABLE TRIGGER trg_customer_service_event_append_only;
ALTER TABLE public.customer_service_event ALTER COLUMN stream_pos SET NOT NULL;
CREATE UNIQUE INDEX i_cse_stream_pos ON public.customer_service_event (stream_pos);
CREATE INDEX i_cse_org_ws_stream_pos ON public.customer_service_event
    (organization_id, workspace_id, stream_pos);

CREATE SEQUENCE public.cs_event_stream_position AS bigint CACHE 1;
SELECT pg_catalog.setval(
    'public.cs_event_stream_position'::regclass,
    GREATEST(COALESCE(max(stream_pos), 0), 1),
    COALESCE(max(stream_pos), 0) >= 1
)
FROM public.customer_service_event;

CREATE FUNCTION public.fn_cs_event_stream_position() RETURNS trigger
LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog AS $$
BEGIN
    IF TG_OP = 'UPDATE' THEN
        IF NEW.stream_pos IS DISTINCT FROM OLD.stream_pos THEN
            RAISE EXCEPTION 'customer-service event stream position is immutable' USING ERRCODE = '23514';
        END IF;
        RETURN NEW;
    END IF;

    -- A later insert in this workspace waits for this transaction to commit or roll back.
    PERFORM pg_catalog.pg_advisory_xact_lock(pg_catalog.hashtextextended(
        concat_ws(':', 'cs-event-stream', NEW.organization_id, NEW.workspace_id), 0
    ));
    NEW.stream_pos := pg_catalog.nextval('public.cs_event_stream_position'::regclass);
    RETURN NEW;
END
$$;
CREATE TRIGGER trg_cs_event_stream_position
BEFORE INSERT OR UPDATE OF stream_pos ON public.customer_service_event
FOR EACH ROW EXECUTE FUNCTION public.fn_cs_event_stream_position();
