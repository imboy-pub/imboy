SET LOCAL lock_timeout = '5s';

DO $$
BEGIN
    -- The projector reads the projected table before the intent table.
    -- Refuse a busy downgrade instead of racing a reader or writer.
    LOCK TABLE public.msg_journal_c2g_channel_admission,
               public.msg_journal_c2g_channel_admission_intent
        IN ACCESS EXCLUSIVE MODE NOWAIT;
    IF EXISTS (SELECT 1 FROM public.msg_journal_c2g_channel_admission_intent)
        OR EXISTS (SELECT 1 FROM public.msg_journal_c2g_channel_admission) THEN
        RAISE EXCEPTION 'cannot downgrade with pending or projected channel admission WAL events'
            USING ERRCODE = '55000';
    END IF;
END
$$;

DROP FUNCTION public.fn_msg_journal_c2g_project_channel_admission(bigint,bigint,bigint,bigint,text,text,bigint);
REVOKE INSERT (id,group_id,user_id,role,is_join,join_mode,status,created_at,updated_at)
    ON public.group_member FROM v5_fn_owner;
REVOKE SELECT ON public.msg_journal_c2g_parent_authority_intent, public.channel FROM v5_fn_owner;
DROP TRIGGER trg_msg_journal_c2g_member_insert_fence ON public.group_member;
DROP TRIGGER trg_msg_journal_c2g_member_fence ON public.group_member;
CREATE TRIGGER trg_msg_journal_c2g_member_fence
BEFORE INSERT OR DELETE OR UPDATE OF group_id,user_id,status,role ON public.group_member
FOR EACH ROW EXECUTE FUNCTION public.fn_msg_journal_c2g_control_fence();
DROP TABLE public.msg_journal_c2g_channel_admission;
DROP TABLE public.msg_journal_c2g_channel_admission_intent;
