-- BE08 (RUN IMBOY_APP_DECOUPLING_20261203_RUN01): system sender identity —
-- enterprise_message_origin gains integration-system origin legs (ADR-05
-- sender_kind three values; surgery A.3 DDL, explicit-column form isomorphic
-- to BE12 migration 00000301).
--
-- Historical rows keep every existing column byte-identical: the only
-- backfill is the new derived-identity column origin_kind =
-- 'enterprise_application' (PRD §7.4 — no historical rewrite beyond the new
-- column itself).
--
-- Contract deltas vs the be08-be14-surgery.md A.3 draft (library reality
-- wins, R-16 v2 / SHADOW-01 discipline):
--   * enterprise_integration_system has NO organization_id column
--     (systems are global; org scoping lives in
--     enterprise_integration_org_binding, resolved at authentication by
--     SD-01). The drafted composite FK
--     (organization_id, integration_system_id) is therefore unimplementable;
--     this migration uses a single-column FK to
--     enterprise_integration_system(id). Org-side integrity is guaranteed by
--     the BE03 authentication chain (origin rows are only written from an
--     authenticated ibs_ Ctx whose organization_id came from the binding).

ALTER TABLE enterprise_message_origin
    ADD COLUMN origin_kind text;

UPDATE enterprise_message_origin
    SET origin_kind = 'enterprise_application';

ALTER TABLE enterprise_message_origin
    ALTER COLUMN origin_kind SET NOT NULL,
    ADD CONSTRAINT ck_emo_origin_kind
        CHECK (origin_kind = ANY (ARRAY['enterprise_application'::text, 'integration_system'::text])),
    ADD COLUMN integration_system_id bigint,
    ALTER COLUMN application_id DROP NOT NULL,
    ADD CONSTRAINT fk_emo_integration_system
        FOREIGN KEY (integration_system_id)
        REFERENCES enterprise_integration_system(id) ON DELETE RESTRICT,
    ADD CONSTRAINT ck_emo_origin_identity CHECK (
        (origin_kind = 'enterprise_application')
            = (application_id IS NOT NULL AND integration_system_id IS NULL)
        AND (origin_kind = 'integration_system')
            = (application_id IS NULL AND integration_system_id IS NOT NULL)),
    ADD CONSTRAINT ck_emo_system_no_uid CHECK (
        origin_kind <> 'integration_system' OR sender_user_id IS NULL);

-- sender_kind widens to three values (drop+recreate, migration 00000241
-- precedent). ck_emo_human_sender (00000140) stays untouched — it already
-- forces system rows to carry a NULL sender_user_id; ck_emo_system_no_uid
-- restates that invariant on the origin_kind axis.
ALTER TABLE enterprise_message_origin DROP CONSTRAINT ck_emo_sender_kind;

ALTER TABLE enterprise_message_origin
    ADD CONSTRAINT ck_emo_sender_kind
        CHECK (sender_kind = ANY (ARRAY['application'::text, 'human'::text, 'system'::text]));
