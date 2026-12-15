SET lock_timeout = '5s';
SET statement_timeout = '15min';

LOCK TABLE public.enterprise_organization_announcement_push, public.enterprise_organization_announcement_read
    IN ACCESS EXCLUSIVE MODE;

DO $$
BEGIN
    IF EXISTS (SELECT 1 FROM public.enterprise_organization_announcement_read)
        OR EXISTS (SELECT 1 FROM public.enterprise_organization_announcement_push)
    THEN
        RAISE EXCEPTION 'Cannot roll back enterprise announcement delivery state with retained rows';
    END IF;
END;
$$;

DROP TABLE public.enterprise_organization_announcement_push;
DROP TABLE public.enterprise_organization_announcement_read;
