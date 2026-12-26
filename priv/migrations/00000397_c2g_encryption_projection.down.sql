-- Do not roll back to writers unaware of a live encryption requirement.
DO $$
BEGIN
    IF EXISTS (SELECT 1 FROM public."group" g JOIN public.msg_journal_c2g_cutover c
               ON c.group_id=g.id WHERE g.e2ee_mode=1) THEN
        RAISE EXCEPTION 'Journal group encryption is active';
    END IF;
END
$$;
DROP FUNCTION public.fn_msg_journal_c2g_project_encryption(bigint,bigint);
REVOKE UPDATE (e2ee_mode) ON public."group" FROM v5_fn_owner;
DROP TRIGGER trg_msg_journal_c2g_encryption_fence ON public."group";
DROP TRIGGER trg_msg_journal_c2g_group_fence ON public."group";
CREATE TRIGGER trg_msg_journal_c2g_group_fence
BEFORE DELETE OR UPDATE OF status,e2ee_mode,owner_uid,scope,workspace_id ON public."group"
FOR EACH ROW EXECUTE FUNCTION public.fn_msg_journal_c2g_control_fence();
