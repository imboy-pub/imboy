DO $$
BEGIN
    IF EXISTS (SELECT 1 FROM public.msg_journal_c2g_dissolution) THEN
        RAISE EXCEPTION 'Cannot roll back committed Journal group dissolution projection';
    END IF;
END
$$;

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

DROP TABLE public.msg_journal_c2g_dissolution;
