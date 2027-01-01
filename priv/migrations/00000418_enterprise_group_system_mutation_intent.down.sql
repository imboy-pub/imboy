-- Destructive downgrade is inadmissible with an outstanding Ra operation;
-- never discard a pending intent to make a downgrade pass.
DO $$
BEGIN
    IF EXISTS (SELECT 1 FROM public.enterprise_group_system_mutation_intent
        WHERE settled_at IS NULL OR decision='committed') THEN
        RAISE EXCEPTION 'pending or committed typed member receipt requires compatible reader recovery' USING ERRCODE='55000';
    END IF;
END
$$;
DROP FUNCTION public.fn_egsm_projected_receipt(bytea,bytea);
DROP FUNCTION public.fn_egsm_apply_projection(bytea,bytea,jsonb,bigint);
DROP FUNCTION public.fn_egsm_backfill_projection(bytea,bytea,bigint,bigint);
DROP FUNCTION public.fn_egsm_lock_projection(bytea,bytea,bytea,bigint,bigint,bigint,bigint,bigint,bigint,bytea,bigint,bigint,text,bytea,bytea,text,text);
DROP FUNCTION public.fn_egsm_workspace_revision_snapshot(bytea,bigint);
REVOKE USAGE ON SEQUENCE public.channel_admin_notice_revision_seq FROM imboy_journal_role_projector;
REVOKE USAGE ON SEQUENCE public.group_member_generation_id_seq FROM v5_fn_owner;
REVOKE EXECUTE ON FUNCTION public.fn_msg_journal_c2g_refresh_member_count(bigint) FROM v5_fn_owner;
REVOKE SELECT(group_id,user_id,generation_no,start_seq,end_seq),
    INSERT(group_id,user_id,generation_no,start_seq),
    UPDATE(end_seq,close_reason,updated_at) ON public.group_member_generation FROM v5_fn_owner;
REVOKE SELECT(workspace_id,user_id,status),
    INSERT(workspace_id,user_id,role,status,joined_at,created_at,updated_at)
    ON public.workspace_member FROM v5_fn_owner;
REVOKE SELECT(id), UPDATE(id) ON public.organization FROM v5_fn_owner;
DROP TABLE public.enterprise_group_system_mutation_target;
DROP TABLE public.enterprise_group_system_mutation_intent;
