SET lock_timeout = '5s';
SET statement_timeout = '15min';

LOCK TABLE public.enterprise_announcement_delivery, public.enterprise_organization_announcement
    IN ACCESS EXCLUSIVE MODE;

DO $$
BEGIN
    IF EXISTS (SELECT 1 FROM public.enterprise_announcement_delivery)
        OR EXISTS (SELECT 1 FROM public.enterprise_organization_announcement) THEN
        RAISE EXCEPTION 'Cannot roll back enterprise_announcement_delivery with retained rows';
    END IF;
END;
$$;

DROP TABLE public.enterprise_organization_announcement;
DROP TABLE public.enterprise_announcement_delivery;
