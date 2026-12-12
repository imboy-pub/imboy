ALTER TABLE public."group"
    ADD COLUMN group_edit_revision bigint NOT NULL DEFAULT 0
    CHECK (group_edit_revision >= 0);

CREATE SEQUENCE public.group_edit_revision_seq AS bigint;
GRANT USAGE ON SEQUENCE public.group_edit_revision_seq TO v5_app_runtime;

CREATE FUNCTION public.fn_group_edit_revision() RETURNS trigger
LANGUAGE plpgsql SET search_path = pg_catalog, public AS $$
BEGIN
    NEW.group_edit_revision := nextval('public.group_edit_revision_seq');
    RETURN NEW;
END;
$$;

CREATE TRIGGER group_edit_revision
BEFORE UPDATE OF title, avatar, introduction ON public."group"
FOR EACH ROW EXECUTE FUNCTION public.fn_group_edit_revision();
