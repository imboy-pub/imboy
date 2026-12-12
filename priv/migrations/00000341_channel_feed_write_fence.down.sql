LOCK TABLE public.channel IN ACCESS EXCLUSIVE MODE;
DO $$
BEGIN
    IF EXISTS (SELECT 1 FROM public.channel WHERE journal_feed_owned) THEN
        RAISE EXCEPTION 'cannot remove the fence while Journal owns channel feeds' USING ERRCODE='55000';
    END IF;
END
$$;
DROP TRIGGER trg_channel_order_feed_audience_fence ON public.channel_order;
DROP TRIGGER trg_channel_feed_audience_fence ON public.channel_subscription;
DROP FUNCTION public.fn_channel_feed_audience_fence();
DROP TRIGGER trg_workspace_feed_status_fence ON public.workspace;
DROP FUNCTION public.fn_workspace_feed_status_fence();
DROP TRIGGER trg_channel_feed_write_fence ON public.channel_message;
DROP FUNCTION public.fn_channel_feed_write_fence();
DROP TRIGGER trg_channel_feed_ownership_monotonic ON public.channel;
DROP FUNCTION public.fn_channel_feed_ownership_monotonic();
ALTER TABLE public.channel DROP COLUMN journal_feed_owned;
