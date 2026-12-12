SET LOCAL lock_timeout = '5s';
LOCK TABLE public.customer_service_event IN ACCESS EXCLUSIVE MODE;

DO $$
BEGIN
    IF EXISTS (SELECT 1 FROM public.customer_service_event WHERE stream_pos <> id) THEN
        RAISE EXCEPTION 'cannot remove issued customer-service stream positions' USING ERRCODE = '55000';
    END IF;
END
$$;
DROP TRIGGER trg_cs_event_stream_position ON public.customer_service_event;
DROP FUNCTION public.fn_cs_event_stream_position();
DROP SEQUENCE public.cs_event_stream_position;
ALTER TABLE public.customer_service_event DROP COLUMN stream_pos;
