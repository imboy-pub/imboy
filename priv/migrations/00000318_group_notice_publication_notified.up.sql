ALTER TABLE public.group_notice
    ADD COLUMN publication_notified boolean NOT NULL DEFAULT false;

CREATE FUNCTION public.group_notice_reset_publication_notified()
RETURNS trigger
LANGUAGE plpgsql
AS $$
BEGIN
    IF NEW.status <> 1 THEN
        NEW.publication_notified := false;
    END IF;
    RETURN NEW;
END;
$$;

CREATE TRIGGER group_notice_reset_publication_notified
BEFORE UPDATE OF status ON public.group_notice
FOR EACH ROW EXECUTE FUNCTION public.group_notice_reset_publication_notified();
