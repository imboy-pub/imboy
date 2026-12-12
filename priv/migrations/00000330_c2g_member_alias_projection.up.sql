GRANT EXECUTE ON FUNCTION public.fn_msg_journal_c2g_current_member(bigint,bigint) TO v5_fn_owner;

GRANT SELECT (group_id, user_id, status, updated_at) ON public.group_member TO v5_fn_owner;

GRANT UPDATE (alias, description, updated_at) ON public.group_member TO v5_fn_owner;

CREATE FUNCTION public.fn_msg_journal_c2g_project_member_alias(
    target_group bigint, target_epoch bigint, target_user bigint, target_version bigint,
    new_alias text, new_description text
) RETURNS boolean LANGUAGE sql SECURITY DEFINER SET search_path=pg_catalog,public AS $$
    WITH changed AS (
        UPDATE public.group_member gm
        SET alias=new_alias, description=new_description,
            updated_at=GREATEST(gm.updated_at,clock_timestamp())
        FROM public.msg_journal_c2g_cutover gc
        WHERE gc.group_id=target_group AND gc.cutover_epoch=target_epoch
          AND gm.group_id=gc.group_id AND gm.user_id=target_user AND gm.status=1
          AND public.fn_msg_journal_c2g_current_member(gm.group_id, gm.user_id)
          AND COALESCE((
              SELECT MAX(rj.member_version) FROM public.msg_journal_c2g_member_rejoin rj
              WHERE rj.group_id=target_group AND rj.cutover_epoch=target_epoch AND rj.user_id=target_user
          ),1)=target_version
        RETURNING 1
    )
    SELECT count(*)=1 FROM changed
$$;
ALTER FUNCTION public.fn_msg_journal_c2g_project_member_alias(bigint,bigint,bigint,bigint,text,text)
    OWNER TO v5_fn_owner;
REVOKE ALL ON FUNCTION public.fn_msg_journal_c2g_project_member_alias(bigint,bigint,bigint,bigint,text,text)
    FROM PUBLIC;
GRANT EXECUTE ON FUNCTION public.fn_msg_journal_c2g_project_member_alias(bigint,bigint,bigint,bigint,text,text)
    TO v5_app_runtime;
