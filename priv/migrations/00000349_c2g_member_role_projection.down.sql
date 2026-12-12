DROP FUNCTION public.fn_msg_journal_c2g_project_member_role(bigint,bigint,bigint,bigint,bigint,bigint,text,integer);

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

REVOKE SELECT (role), UPDATE (role) ON public.group_member FROM v5_fn_owner;
REVOKE SELECT (discussion_group_id) ON public.channel FROM v5_fn_owner;
REVOKE UPDATE (owner_uid,updated_at)
    ON public."group" FROM v5_fn_owner;
REVOKE SELECT, INSERT, UPDATE ON public.msg_journal_projector_checkpoint
    FROM imboy_journal_role_projector;
