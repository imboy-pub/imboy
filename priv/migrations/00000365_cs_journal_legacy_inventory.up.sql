SET LOCAL lock_timeout = '5s';
LOCK TABLE public.enterprise_conversation, public.enterprise_message IN ACCESS EXCLUSIVE MODE NOWAIT;

ALTER TABLE public.enterprise_conversation
    ADD COLUMN journal_cs_enrollment_id bytea,
    ADD COLUMN journal_cs_enrollment_session_id bigint,
    ADD COLUMN journal_cs_inventory_count bigint,
    ADD CONSTRAINT ck_cs_journal_enrollment_shape CHECK (
        (journal_cs_enrollment_id IS NULL AND journal_cs_enrollment_session_id IS NULL AND journal_cs_inventory_count IS NULL)
        OR (journal_cs_enrollment_id IS NOT NULL AND octet_length(journal_cs_enrollment_id)=32
            AND journal_cs_enrollment_session_id IS NOT NULL AND journal_cs_enrollment_session_id>0
            AND journal_cs_inventory_count IS NOT NULL AND journal_cs_inventory_count>=0)
    );

CREATE TABLE public.cs_journal_legacy_inventory (
    organization_id bigint NOT NULL,
    workspace_id bigint NOT NULL,
    conversation_id bigint NOT NULL,
    request_key bytea NOT NULL CHECK (
        octet_length(request_key)=39 AND substring(request_key FROM 1 FOR 7)=convert_to('cs-msg:', 'UTF8')
    ),
    PRIMARY KEY (organization_id, workspace_id, conversation_id, request_key),
    FOREIGN KEY (organization_id, workspace_id, conversation_id)
        REFERENCES public.enterprise_conversation (organization_id, workspace_id, id) ON DELETE RESTRICT
);

CREATE FUNCTION public.fn_cs_journal_enrollment_guard() RETURNS trigger
LANGUAGE plpgsql SET search_path=pg_catalog,public AS $$
BEGIN
    IF OLD.journal_cs_enrollment_id IS NOT NULL THEN
        IF TG_OP='DELETE' THEN
            RAISE EXCEPTION 'cannot remove a Journal-enrolled customer-service conversation' USING ERRCODE='55000';
        END IF;
        IF (OLD.organization_id, OLD.workspace_id, OLD.id, OLD.journal_cs_enrollment_id,
            OLD.journal_cs_enrollment_session_id, OLD.journal_cs_inventory_count)
            IS DISTINCT FROM
           (NEW.organization_id, NEW.workspace_id, NEW.id, NEW.journal_cs_enrollment_id,
            NEW.journal_cs_enrollment_session_id, NEW.journal_cs_inventory_count) THEN
            RAISE EXCEPTION 'cannot change a frozen customer-service inventory' USING ERRCODE='55000';
        END IF;
    ELSIF TG_OP='UPDATE' AND NEW.journal_cs_enrollment_id IS NOT NULL AND
          current_setting('imboy.cs_journal_inventory_capture',true) IS DISTINCT FROM
          concat_ws(':',NEW.organization_id,NEW.workspace_id,NEW.id) THEN
        RAISE EXCEPTION 'customer-service enrollment requires a capture transaction' USING ERRCODE='55000';
    END IF;
    IF TG_OP='DELETE' THEN RETURN OLD; END IF;
    RETURN NEW;
END
$$;

CREATE TRIGGER trg_cs_journal_enrollment_guard
BEFORE DELETE OR UPDATE OF organization_id, workspace_id, id, journal_cs_enrollment_id,
    journal_cs_enrollment_session_id, journal_cs_inventory_count ON public.enterprise_conversation
FOR EACH ROW EXECUTE FUNCTION public.fn_cs_journal_enrollment_guard();

CREATE FUNCTION public.fn_cs_journal_inventory_immutable() RETURNS trigger
LANGUAGE plpgsql SET search_path=pg_catalog,public AS $$
DECLARE
    enrolled bytea;
BEGIN
    IF TG_OP <> 'INSERT' THEN
        RAISE EXCEPTION 'cannot change captured customer-service request keys' USING ERRCODE='55000';
    END IF;
    SELECT c.journal_cs_enrollment_id INTO STRICT enrolled
    FROM public.enterprise_conversation c
    WHERE (c.organization_id,c.workspace_id,c.id)=(NEW.organization_id,NEW.workspace_id,NEW.conversation_id)
    FOR SHARE;
    IF enrolled IS NOT NULL THEN
        RAISE EXCEPTION 'cannot grow a frozen customer-service inventory' USING ERRCODE='55000';
    END IF;
    IF current_setting('imboy.cs_journal_inventory_capture',true) IS DISTINCT FROM
       concat_ws(':',NEW.organization_id,NEW.workspace_id,NEW.conversation_id) THEN
        RAISE EXCEPTION 'customer-service inventory requires a capture transaction' USING ERRCODE='55000';
    END IF;
    RETURN NEW;
END
$$;

CREATE TRIGGER trg_cs_journal_inventory_immutable
BEFORE INSERT OR UPDATE OR DELETE ON public.cs_journal_legacy_inventory
FOR EACH ROW EXECUTE FUNCTION public.fn_cs_journal_inventory_immutable();

CREATE FUNCTION public.fn_cs_journal_canonical_write_fence() RETURNS trigger
LANGUAGE plpgsql SET search_path=pg_catalog,public AS $$
DECLARE
    enrolled boolean;
    owned boolean;
    expected text;
BEGIN
    IF TG_OP='UPDATE' THEN
        IF (OLD.organization_id,OLD.workspace_id,OLD.conversation_id,OLD.id,OLD.client_msg_id) IS NOT DISTINCT FROM
           (NEW.organization_id,NEW.workspace_id,NEW.conversation_id,NEW.id,NEW.client_msg_id) THEN
            RETURN NEW;
        END IF;
        SELECT bool_or(scope.blocked) INTO enrolled FROM (
            SELECT c.journal_cs_owned OR c.journal_cs_enrollment_id IS NOT NULL AS blocked
            FROM public.enterprise_conversation c
            WHERE (c.organization_id,c.workspace_id,c.id) IN (
                (OLD.organization_id,OLD.workspace_id,OLD.conversation_id),
                (NEW.organization_id,NEW.workspace_id,NEW.conversation_id)
            )
            ORDER BY c.organization_id,c.workspace_id,c.id FOR SHARE
        ) AS scope;
        IF enrolled THEN
            RAISE EXCEPTION 'cannot change the identity of a Journal-enrolled customer-service message'
                USING ERRCODE='55000';
        END IF;
        RETURN NEW;
    END IF;

    SELECT c.journal_cs_enrollment_id IS NOT NULL, c.journal_cs_owned INTO enrolled,owned
    FROM public.enterprise_conversation c
    WHERE (c.organization_id,c.workspace_id,c.id)=(NEW.organization_id,NEW.workspace_id,NEW.conversation_id)
    FOR SHARE;
    IF enrolled OR owned THEN
        expected := concat_ws(':',NEW.organization_id,NEW.workspace_id,NEW.conversation_id,NEW.id,
                              encode(sha256(convert_to(NEW.client_msg_id,'UTF8')),'hex'));
        IF NOT (enrolled AND owned) OR
           current_setting('imboy.cs_journal_verified_projection',true) IS DISTINCT FROM expected THEN
            RAISE EXCEPTION 'customer-service canonical writes require a verified Journal projection'
                USING ERRCODE='55000';
        END IF;
    END IF;
    RETURN NEW;
END
$$;

CREATE TRIGGER trg_cs_journal_canonical_write_fence
BEFORE INSERT OR UPDATE OF organization_id, workspace_id, conversation_id, id, client_msg_id
ON public.enterprise_message FOR EACH ROW EXECUTE FUNCTION public.fn_cs_journal_canonical_write_fence();
