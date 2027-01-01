-- Never strand a workspace intent/fence in an older personal-only coordinator.
DO $$ BEGIN
    IF EXISTS (
        SELECT 1 FROM public.msg_journal_c2g_activation_intent i
        LEFT JOIN public."group" g ON g.id=i.group_id WHERE g.scope IS DISTINCT FROM 'personal'
    ) THEN
        RAISE EXCEPTION 'cannot remove outstanding non-personal or unclassified group activation intents'
            USING ERRCODE='55000';
    END IF;
END $$;
-- Restore the exact 415 routine (ownership and permissions remain unchanged).
CREATE OR REPLACE FUNCTION public.fn_msg_journal_c2g_prepare_activation(
    target_group bigint, target_tenant text
) RETURNS bigint LANGUAGE plpgsql STRICT SECURITY DEFINER
SET search_path=pg_catalog,public AS $$
DECLARE
    baseline jsonb;
    high_water bigint;
    existing_epoch bigint;
BEGIN
    IF NOT EXISTS (
        SELECT 1 FROM pg_catalog.pg_locks
        WHERE pid=pg_backend_pid() AND relation='public.channel'::regclass
          AND granted AND mode IN ('RowExclusiveLock','ShareRowExclusiveLock','ExclusiveLock','AccessExclusiveLock')
    ) THEN
        RAISE EXCEPTION 'activation requires channel management lock' USING ERRCODE='55000';
    END IF;
    IF NOT EXISTS (
        SELECT 1 FROM public."group" g
        WHERE g.id=target_group AND g.status=1 AND g.scope='personal' AND g.e2ee_mode=0
          AND NOT EXISTS (SELECT 1 FROM public.channel c WHERE c.discussion_group_id=g.id)
        FOR UPDATE OF g
    ) THEN RETURN NULL; END IF;
    IF NOT EXISTS (
        SELECT 1 FROM public.msg_journal_c2g_activation_intent i
        WHERE i.group_id=target_group AND i.tenant=target_tenant
    ) THEN RETURN NULL; END IF;
    SELECT c.cutover_epoch INTO existing_epoch
    FROM public.msg_journal_c2g_cutover c WHERE c.group_id=target_group;
    IF FOUND THEN RETURN existing_epoch; END IF;

    SELECT jsonb_object_agg(user_id::text,jsonb_build_object(
        'muted_until_ms',greatest(0,coalesce(floor(extract(epoch FROM mute_until)*1000),0))::bigint))
    INTO baseline FROM (
        SELECT gm.user_id,gm.mute_until FROM public.group_member gm
        WHERE gm.group_id=target_group AND gm.status=1 AND gm.role>=1 LIMIT 5001
    ) members HAVING count(*) BETWEEN 1 AND 5000 AND count(DISTINCT user_id)=count(*);
    IF baseline IS NULL THEN RETURN NULL; END IF;

    SELECT coalesce((SELECT seq FROM public.msg_store_seq WHERE conv_key=('c2g:' || target_group::text)),0)
    INTO high_water;
    INSERT INTO public.msg_journal_c2g_cutover(group_id,cutover_epoch,pg_high_water_seq,member_baseline)
    VALUES(target_group,1,high_water,baseline)
    ON CONFLICT (group_id) DO NOTHING;
    SELECT c.cutover_epoch INTO existing_epoch
      FROM public.msg_journal_c2g_cutover c WHERE c.group_id=target_group;
    RETURN existing_epoch;
END
$$;
