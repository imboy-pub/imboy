-- A downgrade cannot reopen PostgreSQL writers for a fenced group.
DO $$
BEGIN
    LOCK TABLE public.msg_journal_c2g_cutover IN ACCESS EXCLUSIVE MODE;
    IF EXISTS (SELECT 1 FROM public.msg_journal_c2g_cutover) THEN
        RAISE EXCEPTION 'Cannot remove a populated Journal group write fence';
    END IF;
    DROP TRIGGER trg_msg_journal_c2g_member_fence ON public.group_member;
    DROP TRIGGER trg_msg_journal_c2g_group_fence ON public."group";
    DROP TRIGGER trg_msg_journal_c2g_channel_binding_fence ON public.channel;
    DROP FUNCTION public.fn_msg_journal_c2g_control_fence();
    DROP TRIGGER trg_msg_journal_c2g_policy_update ON public.config;
    DROP TRIGGER trg_msg_journal_c2g_policy_truncate ON public.config;
    DROP FUNCTION public.fn_msg_journal_c2g_refresh_member_count(bigint);
    DROP TABLE public.msg_journal_c2g_member_revocation;
    DROP TABLE public.msg_journal_c2g_cutover;
    DROP FUNCTION public.fn_msg_journal_c2g_policy_fence();
    DROP TABLE public.msg_journal_c2g_policy_fence;
END
$$;
