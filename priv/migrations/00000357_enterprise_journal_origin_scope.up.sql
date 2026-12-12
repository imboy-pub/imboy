-- WAL admission verifies the target organization independently of the app's home.
-- Keep the existing co-ownership constraint on all non-Journal insert paths.
ALTER TABLE public.enterprise_message_origin
    ADD COLUMN journal_projected boolean NOT NULL DEFAULT false,
    ADD COLUMN journal_from_id bigint,
    ADD COLUMN journal_to_id bigint,
    ADD COLUMN legacy_application_organization_id bigint GENERATED ALWAYS AS (
        CASE WHEN NOT journal_projected THEN organization_id END
    ) STORED,
    ADD COLUMN journal_organization_id bigint GENERATED ALWAYS AS (
        CASE WHEN journal_projected THEN organization_id END
    ) STORED;

ALTER TABLE public.enterprise_message_origin
    DROP CONSTRAINT fk_emo_application,
    ADD CONSTRAINT fk_emo_application FOREIGN KEY (legacy_application_organization_id, application_id)
        REFERENCES public.enterprise_application(organization_id,id) ON DELETE RESTRICT,
    ADD CONSTRAINT fk_emo_application_identity FOREIGN KEY (application_id)
        REFERENCES public.enterprise_application(id) ON DELETE RESTRICT,
    ADD CONSTRAINT fk_emo_journal_organization FOREIGN KEY (journal_organization_id)
        REFERENCES public.organization(id) ON DELETE RESTRICT,
    ADD CONSTRAINT ck_emo_journal_direct CHECK (
        (journal_projected AND conversation_kind = 'direct'
            AND journal_from_id IS NOT NULL AND journal_from_id > 0
            AND journal_to_id IS NOT NULL AND journal_to_id > 0 AND journal_from_id <> journal_to_id)
        OR (NOT journal_projected AND journal_from_id IS NULL AND journal_to_id IS NULL)
    );
