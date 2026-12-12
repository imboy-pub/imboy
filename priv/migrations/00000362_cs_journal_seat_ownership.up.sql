-- Seat/assignment triggers take their own relation before reading the identity.
LOCK TABLE public.customer_service_seat, public.organization_business_identity_assignment IN ACCESS EXCLUSIVE MODE;
ALTER TABLE public.organization_business_identity
    ADD COLUMN journal_cs_seat_owned boolean NOT NULL DEFAULT false,
    ADD CONSTRAINT ck_cs_journal_seat_function CHECK (NOT journal_cs_seat_owned OR function_key='customer_service');

CREATE FUNCTION public.fn_cs_journal_seat_identity_fence() RETURNS trigger
LANGUAGE plpgsql AS $$
BEGIN
    IF OLD.journal_cs_seat_owned THEN
        IF TG_OP='DELETE' THEN
            RAISE EXCEPTION 'cannot remove a Journal-owned seat identity' USING ERRCODE='55000';
        END IF;
        IF NOT NEW.journal_cs_seat_owned OR
           (OLD.organization_id, OLD.id) IS DISTINCT FROM (NEW.organization_id, NEW.id) THEN
            RAISE EXCEPTION 'cannot change Journal seat identity ownership' USING ERRCODE='55000';
        END IF;
        IF OLD.status IS DISTINCT FROM NEW.status AND
           current_setting('imboy.cs_seat_journal_prepared',true) IS DISTINCT FROM
           concat_ws(':',OLD.organization_id,OLD.id) THEN
            RAISE EXCEPTION 'seat identity status change requires a Journal revision' USING ERRCODE='55000';
        END IF;
    END IF;
    IF TG_OP='DELETE' THEN RETURN OLD; END IF;
    RETURN NEW;
END
$$;

CREATE TRIGGER trg_cs_journal_seat_identity_fence
BEFORE DELETE OR UPDATE OF id, organization_id, status, journal_cs_seat_owned
ON public.organization_business_identity FOR EACH ROW
EXECUTE FUNCTION public.fn_cs_journal_seat_identity_fence();

CREATE FUNCTION public.fn_cs_journal_seat_fact_fence() RETURNS trigger
LANGUAGE plpgsql AS $$
DECLARE
    org bigint;
    identity bigint;
    owned boolean;
    old_owned boolean;
BEGIN
    IF TG_OP='DELETE' THEN
        org := OLD.organization_id;
        identity := OLD.business_identity_id;
    ELSE
        org := NEW.organization_id;
        identity := NEW.business_identity_id;
    END IF;

    IF TG_OP='UPDATE' THEN
        IF (OLD.organization_id,OLD.business_identity_id) IS DISTINCT FROM
           (NEW.organization_id,NEW.business_identity_id) THEN
            SELECT i.journal_cs_seat_owned INTO old_owned
              FROM public.organization_business_identity i
             WHERE (i.organization_id,i.id)=(OLD.organization_id,OLD.business_identity_id) FOR SHARE;
            IF old_owned THEN
                RAISE EXCEPTION 'cannot move a Journal-owned seat fact' USING ERRCODE='55000';
            END IF;
        ELSIF TG_TABLE_NAME='customer_service_seat' THEN
            IF OLD.enabled IS NOT DISTINCT FROM NEW.enabled THEN RETURN NEW; END IF;
        ELSIF (OLD.user_id,OLD.status,OLD.ended_at,OLD.function_key) IS NOT DISTINCT FROM
              (NEW.user_id,NEW.status,NEW.ended_at,NEW.function_key) THEN
            RETURN NEW;
        END IF;
    END IF;

    SELECT i.journal_cs_seat_owned INTO owned
      FROM public.organization_business_identity i
     WHERE (i.organization_id,i.id)=(org,identity) FOR SHARE;
    IF owned AND current_setting('imboy.cs_seat_journal_prepared',true) IS DISTINCT FROM
                 concat_ws(':',org,identity) THEN
        RAISE EXCEPTION 'seat fact change requires a Journal revision' USING ERRCODE='55000';
    END IF;
    IF TG_OP='DELETE' THEN RETURN OLD; END IF;
    RETURN NEW;
END
$$;

CREATE TRIGGER trg_cs_journal_seat_enabled_fence
BEFORE INSERT OR DELETE OR UPDATE OF organization_id,business_identity_id,enabled
ON public.customer_service_seat FOR EACH ROW EXECUTE FUNCTION public.fn_cs_journal_seat_fact_fence();

CREATE TRIGGER trg_cs_journal_seat_assignment_fence
BEFORE INSERT OR DELETE OR UPDATE OF organization_id,business_identity_id,function_key,status,user_id,ended_at
ON public.organization_business_identity_assignment FOR EACH ROW
EXECUTE FUNCTION public.fn_cs_journal_seat_fact_fence();
