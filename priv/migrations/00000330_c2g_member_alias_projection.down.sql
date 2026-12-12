DROP FUNCTION public.fn_msg_journal_c2g_project_member_alias(bigint,bigint,bigint,bigint,text,text);
REVOKE UPDATE (alias, description, updated_at) ON public.group_member FROM v5_fn_owner;
REVOKE SELECT (group_id, user_id, status, updated_at) ON public.group_member FROM v5_fn_owner;
REVOKE EXECUTE ON FUNCTION public.fn_msg_journal_c2g_current_member(bigint,bigint) FROM v5_fn_owner;
