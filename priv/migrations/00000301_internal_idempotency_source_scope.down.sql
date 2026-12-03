-- BE12 down: converge to the App-only shape (00000136/00000144).
-- Fail-closed one-way tightening: integration rows are deleted first (the
-- table is a 24h-TTL scratch store; production rollback plans its own drain
-- window per the 00000144 down precedent). After deletion every remaining
-- row has source_id = application_id, so the old three-column PK rebuilds
-- without conflicts.
-- erlang_migrate supplies the transaction; do not add BEGIN/COMMIT here.
SET lock_timeout = '5s';
SET statement_timeout = '15min';

DELETE FROM enterprise_internal_idempotency WHERE source_kind <> 'application';

ALTER TABLE enterprise_internal_idempotency
    DROP CONSTRAINT IF EXISTS pk_enterprise_internal_idempotency;
ALTER TABLE enterprise_internal_idempotency
    ADD CONSTRAINT pk_enterprise_internal_idempotency
    PRIMARY KEY (organization_id, application_id, idempotency_key);

ALTER TABLE enterprise_internal_idempotency
    DROP CONSTRAINT IF EXISTS ck_eii_source_pair;
ALTER TABLE enterprise_internal_idempotency
    ALTER COLUMN application_id SET NOT NULL;
ALTER TABLE enterprise_internal_idempotency
    DROP COLUMN IF EXISTS source_id;
ALTER TABLE enterprise_internal_idempotency
    DROP COLUMN IF EXISTS source_kind;
