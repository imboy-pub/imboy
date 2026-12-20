-- Keep direct changes fenced. Only the dedicated projector can materialize
-- a committed one-way change for this specific Journal generation.
DROP TRIGGER trg_msg_journal_c2g_group_fence ON public."group";
CREATE TRIGGER trg_msg_journal_c2g_group_fence
BEFORE DELETE OR UPDATE OF status,owner_uid,scope,workspace_id ON public."group"
FOR EACH ROW EXECUTE FUNCTION public.fn_msg_journal_c2g_control_fence();

CREATE TRIGGER trg_msg_journal_c2g_encryption_fence
BEFORE UPDATE OF e2ee_mode ON public."group" FOR EACH ROW
WHEN (CURRENT_USER <> 'v5_fn_owner' OR OLD.e2ee_mode <> 0 OR NEW.e2ee_mode <> 1)
EXECUTE FUNCTION public.fn_msg_journal_c2g_control_fence();

GRANT UPDATE (e2ee_mode) ON public."group" TO v5_fn_owner;
CREATE FUNCTION public.fn_msg_journal_c2g_project_encryption(target_group bigint, target_epoch bigint)
RETURNS boolean LANGUAGE plpgsql STRICT SECURITY DEFINER
SET search_path=pg_catalog,public AS $$
DECLARE
    mode_now smallint;
BEGIN
    SELECT g.e2ee_mode INTO mode_now
    FROM public."group" g JOIN public.msg_journal_c2g_cutover c ON c.group_id=g.id
    WHERE g.id=target_group AND c.cutover_epoch=target_epoch
    FOR UPDATE OF g;
    IF NOT FOUND THEN RETURN false; END IF;
    IF mode_now=1 THEN RETURN true; END IF;
    UPDATE public."group" SET e2ee_mode=1, updated_at=GREATEST(updated_at,clock_timestamp())
    WHERE id=target_group AND e2ee_mode=0;
    RETURN FOUND;
END
$$;
ALTER FUNCTION public.fn_msg_journal_c2g_project_encryption(bigint,bigint) OWNER TO v5_fn_owner;
REVOKE ALL ON FUNCTION public.fn_msg_journal_c2g_project_encryption(bigint,bigint) FROM PUBLIC;
GRANT EXECUTE ON FUNCTION public.fn_msg_journal_c2g_project_encryption(bigint,bigint)
    TO imboy_journal_role_projector;
