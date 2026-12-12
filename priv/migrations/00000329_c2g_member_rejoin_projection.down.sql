DO $$
BEGIN
    LOCK TABLE public.msg_journal_c2g_member_rejoin_intent,
               public.msg_journal_c2g_member_rejoin IN ACCESS EXCLUSIVE MODE;
    IF EXISTS (SELECT 1 FROM public.msg_journal_c2g_member_rejoin_intent)
        OR EXISTS (SELECT 1 FROM public.msg_journal_c2g_member_rejoin) THEN
        RAISE EXCEPTION 'Cannot roll back Journal group rejoin with durable state';
    END IF;
END
$$;

DROP TABLE public.msg_journal_c2g_member_rejoin_intent;

CREATE OR REPLACE FUNCTION public.fn_msg_journal_c2g_refresh_member_count(target_group bigint)
RETURNS boolean LANGUAGE sql SECURITY DEFINER SET search_path=pg_catalog,public AS $$
    WITH changed AS (
        UPDATE public."group" g
        SET member_count = (
            SELECT count(*) FROM public.group_member gm
            WHERE gm.group_id=target_group AND gm.status=1
            AND NOT EXISTS (
                SELECT 1 FROM public.msg_journal_c2g_member_revocation rv
                JOIN public.msg_journal_c2g_cutover gc ON gc.group_id=rv.group_id
                    AND gc.cutover_epoch=rv.cutover_epoch
                WHERE rv.group_id=gm.group_id AND rv.user_id=gm.user_id
            )
        )
        WHERE g.id=target_group AND EXISTS (
            SELECT 1 FROM public.msg_journal_c2g_cutover WHERE group_id=target_group
        )
        RETURNING 1
    )
    SELECT EXISTS (SELECT 1 FROM changed)
$$;

DROP FUNCTION public.fn_msg_journal_c2g_current_member(bigint,bigint);
DROP TABLE public.msg_journal_c2g_member_rejoin;
