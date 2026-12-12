DROP FUNCTION public.fn_msg_journal_c2g_project_member_mute(bigint,bigint,bigint,bigint,timestamptz);
REVOKE UPDATE (mute_until) ON public.group_member FROM v5_fn_owner;

DROP TRIGGER trg_msg_journal_c2g_member_mute_fence ON public.group_member;
DROP TRIGGER trg_msg_journal_c2g_member_fence ON public.group_member;
CREATE TRIGGER trg_msg_journal_c2g_member_fence
BEFORE INSERT OR DELETE OR UPDATE OF group_id,user_id,status,role,mute_until
ON public.group_member FOR EACH ROW EXECUTE FUNCTION public.fn_msg_journal_c2g_control_fence();
