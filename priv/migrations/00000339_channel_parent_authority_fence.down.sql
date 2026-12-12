DO $$
BEGIN
    LOCK TABLE public.channel IN SHARE ROW EXCLUSIVE MODE;
    LOCK TABLE public.msg_journal_c2g_parent_authority_intent IN SHARE ROW EXCLUSIVE MODE;
    IF EXISTS (
        SELECT 1 FROM public.channel c
        JOIN public.msg_journal_c2g_parent_authority_intent i ON i.group_id=c.discussion_group_id
    ) THEN
        RAISE EXCEPTION 'cannot remove the channel parent fence while discussion authority is initialized'
            USING ERRCODE='55000';
    END IF;
END
$$;

DROP TRIGGER trg_channel_order_parent_ready ON public.channel_order;
DROP TRIGGER trg_channel_order_parent_hold ON public.channel_order;
DROP TRIGGER trg_channel_admin_parent_ready ON public.channel_admin;
DROP TRIGGER trg_channel_admin_parent_hold ON public.channel_admin;
DROP TRIGGER trg_channel_subscription_parent_ready ON public.channel_subscription;
DROP TRIGGER trg_channel_subscription_parent_hold ON public.channel_subscription;
DROP TRIGGER trg_channel_discussion_parent_ready ON public.channel;
DROP TRIGGER trg_channel_discussion_parent_hold ON public.channel;
DROP FUNCTION public.fn_channel_parent_authority_fence();
