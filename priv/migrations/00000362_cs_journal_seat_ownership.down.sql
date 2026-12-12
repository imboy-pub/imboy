LOCK TABLE public.customer_service_seat, public.organization_business_identity_assignment,
    public.organization_business_identity IN ACCESS EXCLUSIVE MODE;
DO $$
BEGIN
    IF EXISTS (SELECT 1 FROM public.organization_business_identity WHERE journal_cs_seat_owned) THEN
        RAISE EXCEPTION 'cannot remove the fence while Journal owns customer-service seats' USING ERRCODE='55000';
    END IF;
END
$$;
DROP TRIGGER trg_cs_journal_seat_assignment_fence ON public.organization_business_identity_assignment;
DROP TRIGGER trg_cs_journal_seat_enabled_fence ON public.customer_service_seat;
DROP FUNCTION public.fn_cs_journal_seat_fact_fence();
DROP TRIGGER trg_cs_journal_seat_identity_fence ON public.organization_business_identity;
DROP FUNCTION public.fn_cs_journal_seat_identity_fence();
ALTER TABLE public.organization_business_identity
    DROP CONSTRAINT ck_cs_journal_seat_function, DROP COLUMN journal_cs_seat_owned;
