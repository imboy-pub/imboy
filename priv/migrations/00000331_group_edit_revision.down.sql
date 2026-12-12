LOCK TABLE public."group" IN ACCESS EXCLUSIVE MODE;
DO $$
BEGIN
    IF (SELECT is_called FROM public.group_edit_revision_seq) THEN
        RAISE EXCEPTION 'group edit revisions have been allocated; preserve the revision sequence';
    END IF;
END;
$$;

DROP TRIGGER group_edit_revision ON public."group";
DROP FUNCTION public.fn_group_edit_revision();
DROP SEQUENCE public.group_edit_revision_seq;
ALTER TABLE public."group" DROP COLUMN group_edit_revision;
