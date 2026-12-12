CREATE OR REPLACE FUNCTION public.fn_msg_journal_c2g_control_fence()
RETURNS trigger LANGUAGE plpgsql AS $$
DECLARE
    old_group bigint;
    new_group bigint;
BEGIN
    IF TG_TABLE_NAME = 'group' THEN
        old_group := OLD.id;
    ELSIF TG_TABLE_NAME = 'channel' THEN
        IF TG_OP <> 'INSERT' THEN old_group := OLD.discussion_group_id; END IF;
        IF TG_OP <> 'DELETE' THEN new_group := NEW.discussion_group_id; END IF;
    ELSE
        IF TG_OP <> 'INSERT' THEN old_group := OLD.group_id; END IF;
        IF TG_OP <> 'DELETE' THEN new_group := NEW.group_id; END IF;
    END IF;

    IF TG_OP = 'UPDATE' AND CURRENT_USER = 'v5_fn_owner'
       AND current_setting('imboy.projecting_group_role', true) = 'on'
    THEN
        IF TG_TABLE_NAME = 'group'
           AND (to_jsonb(NEW) - 'owner_uid' - 'updated_at') =
               (to_jsonb(OLD) - 'owner_uid' - 'updated_at')
        THEN
            RETURN NEW;
        ELSIF TG_TABLE_NAME = 'group_member'
           AND (to_jsonb(NEW) - 'role' - 'updated_at') =
               (to_jsonb(OLD) - 'role' - 'updated_at')
        THEN
            RETURN NEW;
        END IF;
    END IF;
    IF TG_TABLE_NAME <> 'group' THEN
        PERFORM id FROM public."group"
         WHERE id IN (old_group,new_group) ORDER BY id FOR UPDATE;
    END IF;
    IF TG_TABLE_NAME = 'group' AND TG_OP = 'UPDATE' THEN
        IF NEW.status = -1 AND OLD.status = 1
           AND (to_jsonb(NEW) - 'status' - 'updated_at') = (to_jsonb(OLD) - 'status' - 'updated_at')
           AND EXISTS (
               SELECT 1 FROM public.msg_journal_c2g_dissolution d
               JOIN public.msg_journal_c2g_cutover c USING (group_id, cutover_epoch)
               WHERE d.group_id = OLD.id
           )
        THEN
            RETURN NEW;
        END IF;
    END IF;
    IF EXISTS (
        SELECT 1 FROM public.msg_journal_c2g_cutover
         WHERE group_id IN (old_group,new_group)
    ) THEN
        RAISE EXCEPTION 'Journal group authority is fenced' USING ERRCODE = '55000';
    END IF;
    IF TG_OP = 'DELETE' THEN RETURN OLD; END IF;
    RETURN NEW;
END
$$;

GRANT UPDATE (owner_uid, updated_at)
    ON public."group" TO v5_fn_owner;
GRANT SELECT (role), UPDATE (role) ON public.group_member TO v5_fn_owner;
GRANT SELECT (discussion_group_id) ON public.channel TO v5_fn_owner;

CREATE FUNCTION public.fn_msg_journal_c2g_project_member_role(
    target_group bigint, target_epoch bigint, actor_uid bigint, actor_version bigint,
    target_uid bigint, target_version bigint, action_kind text, new_rank integer
) RETURNS boolean LANGUAGE plpgsql STRICT SECURITY DEFINER
SET search_path=pg_catalog,public
SET imboy.projecting_group_role='on'
AS $$
DECLARE
    group_owner bigint;
    actor_role integer;
    target_role integer;
    actor_rank integer;
    target_rank integer;
    persisted_role integer;
BEGIN
    IF actor_uid = target_uid OR NOT (
        (action_kind = 'set_role' AND new_rank BETWEEN 1 AND 4) OR
        (action_kind = 'transfer' AND new_rank IN (1,4))
    ) THEN
        RETURN false;
    END IF;

    SELECT g.owner_uid INTO group_owner
      FROM public."group" g JOIN public.msg_journal_c2g_cutover c ON c.group_id=g.id
     WHERE g.id=target_group AND g.status=1 AND c.cutover_epoch=target_epoch
     FOR UPDATE OF g;
    IF NOT FOUND THEN RETURN false; END IF;

    SELECT max(gm.role) FILTER (WHERE gm.user_id=actor_uid),
           max(gm.role) FILTER (WHERE gm.user_id=target_uid)
      INTO actor_role, target_role
      FROM public.group_member gm
     WHERE gm.group_id=target_group AND gm.user_id IN (actor_uid,target_uid)
       AND gm.status=1
       AND public.fn_msg_journal_c2g_current_member(gm.group_id,gm.user_id)
       AND COALESCE((
           SELECT max(rj.member_version) FROM public.msg_journal_c2g_member_rejoin rj
            WHERE rj.group_id=gm.group_id AND rj.cutover_epoch=target_epoch AND rj.user_id=gm.user_id
       ),1) = CASE WHEN gm.user_id=actor_uid THEN actor_version ELSE target_version END;

    IF actor_role IS NULL OR target_role IS NULL THEN RETURN false; END IF;
    actor_rank := CASE actor_role WHEN 4 THEN 5 WHEN 5 THEN 4 ELSE actor_role END;
    target_rank := CASE target_role WHEN 4 THEN 5 WHEN 5 THEN 4 ELSE target_role END;
    persisted_role := CASE new_rank WHEN 4 THEN 5 ELSE new_rank END;

    IF action_kind = 'set_role' AND actor_rank >= 3
       AND actor_rank > target_rank AND actor_rank > new_rank THEN
        UPDATE public.group_member SET role=persisted_role, updated_at=GREATEST(updated_at,clock_timestamp())
         WHERE group_id=target_group AND user_id=target_uid AND status=1;
        RETURN true;
    ELSIF action_kind = 'transfer' AND group_owner=actor_uid AND actor_rank=5 AND target_rank<5
        AND NOT EXISTS (SELECT 1 FROM public.channel c WHERE c.discussion_group_id=target_group) THEN
        UPDATE public.group_member
           SET role=CASE WHEN user_id=actor_uid THEN persisted_role ELSE 4 END,
               updated_at=GREATEST(updated_at,clock_timestamp())
         WHERE group_id=target_group AND user_id IN (actor_uid,target_uid) AND status=1;
        UPDATE public."group" SET owner_uid=target_uid, updated_at=GREATEST(updated_at,clock_timestamp())
         WHERE id=target_group;
        RETURN true;
    END IF;
    RETURN false;
END
$$;
ALTER FUNCTION public.fn_msg_journal_c2g_project_member_role(bigint,bigint,bigint,bigint,bigint,bigint,text,integer) OWNER TO v5_fn_owner;
REVOKE ALL ON FUNCTION public.fn_msg_journal_c2g_project_member_role(bigint,bigint,bigint,bigint,bigint,bigint,text,integer) FROM PUBLIC;
DO $$
BEGIN
    IF NOT EXISTS (SELECT 1 FROM pg_roles WHERE rolname = 'imboy_journal_role_projector') THEN
        CREATE ROLE imboy_journal_role_projector NOLOGIN NOSUPERUSER NOCREATEDB NOCREATEROLE NOREPLICATION NOBYPASSRLS;
    END IF;
END
$$;
GRANT EXECUTE ON FUNCTION public.fn_msg_journal_c2g_project_member_role(bigint,bigint,bigint,bigint,bigint,bigint,text,integer)
    TO imboy_journal_role_projector;
GRANT SELECT, INSERT, UPDATE ON public.msg_journal_projector_checkpoint
    TO imboy_journal_role_projector;
