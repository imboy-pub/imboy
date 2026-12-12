SET LOCAL lock_timeout = '5s';
LOCK TABLE public.enterprise_message_delivery IN ACCESS EXCLUSIVE MODE NOWAIT;

CREATE FUNCTION public.fn_cs_journal_delivery_ack_fence() RETURNS trigger
LANGUAGE plpgsql SET search_path=pg_catalog,public AS $$
DECLARE
    previous_org bigint := NEW.organization_id;
    previous_workspace bigint := NEW.workspace_id;
    previous_message bigint := NEW.message_id;
    previous_conversation bigint;
    next_conversation bigint;
    previous_owned boolean := false;
    next_owned boolean := false;
    candidate record;
    expected text;
BEGIN
    IF TG_OP = 'UPDATE' THEN
        previous_org := OLD.organization_id;
        previous_workspace := OLD.workspace_id;
        previous_message := OLD.message_id;
    END IF;

    -- Stabilize both delivery targets before reading owner rows, including an
    -- UPDATE that tries to move a row across scopes. Order locks by canonical key.
    FOR candidate IN
        SELECT m.organization_id,m.workspace_id,m.id,m.conversation_id
        FROM public.enterprise_message m
        WHERE (m.organization_id,m.workspace_id,m.id) IN (
            (previous_org,previous_workspace,previous_message),
            (NEW.organization_id,NEW.workspace_id,NEW.message_id)
        )
        ORDER BY m.organization_id,m.workspace_id,m.id
        FOR SHARE
    LOOP
        IF (candidate.organization_id,candidate.workspace_id,candidate.id) =
           (previous_org,previous_workspace,previous_message) THEN
            previous_conversation := candidate.conversation_id;
        END IF;
        IF (candidate.organization_id,candidate.workspace_id,candidate.id) =
           (NEW.organization_id,NEW.workspace_id,NEW.message_id) THEN
            next_conversation := candidate.conversation_id;
        END IF;
    END LOOP;

    FOR candidate IN
        SELECT c.organization_id,c.workspace_id,c.id,c.journal_cs_owned
        FROM public.enterprise_conversation c
        WHERE (c.organization_id,c.workspace_id,c.id) IN (
            (previous_org,previous_workspace,previous_conversation),
            (NEW.organization_id,NEW.workspace_id,next_conversation)
        )
        ORDER BY c.organization_id,c.workspace_id,c.id
        FOR SHARE
    LOOP
        IF (candidate.organization_id,candidate.workspace_id,candidate.id) =
           (previous_org,previous_workspace,previous_conversation) THEN
            previous_owned := candidate.journal_cs_owned;
        END IF;
        IF (candidate.organization_id,candidate.workspace_id,candidate.id) =
           (NEW.organization_id,NEW.workspace_id,next_conversation) THEN
            next_owned := candidate.journal_cs_owned;
        END IF;
    END LOOP;

    IF TG_OP = 'UPDATE' AND previous_owned AND
       (OLD.id,OLD.organization_id,OLD.workspace_id,OLD.message_id,OLD.recipient_ref,OLD.device_id) IS DISTINCT FROM
       (NEW.id,NEW.organization_id,NEW.workspace_id,NEW.message_id,NEW.recipient_ref,NEW.device_id) THEN
        RAISE EXCEPTION 'cannot change the identity of a Journal-owned customer-service delivery'
            USING ERRCODE='55000';
    END IF;

    IF next_owned THEN
        expected := concat_ws(':',NEW.organization_id,NEW.workspace_id,next_conversation,NEW.message_id,
            encode(sha256(convert_to(NEW.recipient_ref,'UTF8')),'hex'),
            encode(sha256(convert_to(NEW.device_id,'UTF8')),'hex'),
            round(extract(epoch FROM NEW.acked_at)*1000)::bigint);
        IF NEW.status IS DISTINCT FROM 'delivered' OR NEW.device_id IS NULL OR NEW.device_id = '' OR
           NEW.acked_at IS NULL OR date_trunc('milliseconds',NEW.acked_at) IS DISTINCT FROM NEW.acked_at OR
           current_setting('imboy.cs_journal_verified_ack_projection',true) IS DISTINCT FROM expected THEN
            RAISE EXCEPTION 'customer-service delivery ACK requires a verified Journal projection'
                USING ERRCODE='55000';
        END IF;
    END IF;
    RETURN NEW;
END
$$;

CREATE TRIGGER trg_cs_journal_delivery_ack_fence
BEFORE INSERT OR UPDATE ON public.enterprise_message_delivery
FOR EACH ROW EXECUTE FUNCTION public.fn_cs_journal_delivery_ack_fence();
