-- Downgrading must not erase the provenance needed to replay any Journal origin.
LOCK TABLE public.enterprise_message_origin IN ACCESS EXCLUSIVE MODE;
DO $$
BEGIN
    IF EXISTS (SELECT 1 FROM public.enterprise_message_origin WHERE journal_projected) THEN
        RAISE EXCEPTION 'Cannot downgrade enterprise origin with Journal projection history'
            USING ERRCODE='55000';
    END IF;
END
$$;

ALTER TABLE public.enterprise_message_origin
    DROP CONSTRAINT fk_emo_application,
    DROP CONSTRAINT fk_emo_application_identity,
    DROP CONSTRAINT fk_emo_journal_organization,
    DROP CONSTRAINT ck_emo_journal_direct,
    DROP COLUMN legacy_application_organization_id,
    DROP COLUMN journal_organization_id,
    DROP COLUMN journal_projected,
    DROP COLUMN journal_from_id,
    DROP COLUMN journal_to_id,
    ADD CONSTRAINT fk_emo_application FOREIGN KEY (organization_id, application_id)
        REFERENCES public.enterprise_application(organization_id,id) ON DELETE RESTRICT;
