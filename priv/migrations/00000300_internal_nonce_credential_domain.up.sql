-- BE03 (RUN IMBOY_APP_DECOUPLING_20261203_RUN01): nonce anti-replay scope
-- becomes the (credential_domain, credential_id, nonce) triple (ADR-01 §1.3).
--
-- FACTUAL CORRECTION TO PREP-03 §A.7 (recorded per its "选型并记录" clause):
-- the "zero schema change" option is void —
-- enterprise_internal_request_nonce.credential_id carries an FK to
-- enterprise_application_credential(id) (00000209), so an ibs_ access key id
-- is rejected by the database (23503) before uniqueness ever matters. The
-- two independent TSID namespaces never made it to the collision question.
--
-- Chosen form (ADR-01 §1.3 triple, belt-and-braces variant):
--   * credential_domain text NOT NULL DEFAULT 'application' — existing rows
--     and the App write path keep byte-identical semantics (default backfill);
--   * PK (credential_domain, credential_id, nonce) — domains can never shadow
--     each other's (id, nonce) slots even in theory;
--   * the App-credential FK is replaced by a guard trigger validating the
--     (domain, id) pair against the right credential table — integrity is
--     preserved for both domains without a cross-domain FK (same pattern as
--     the enterprise source guard triggers, 00000176/00000177).
-- erlang_migrate supplies the transaction; do not add BEGIN/COMMIT here.
SET lock_timeout = '5s';
SET statement_timeout = '15min';

ALTER TABLE enterprise_internal_request_nonce
    ADD COLUMN IF NOT EXISTS credential_domain text NOT NULL DEFAULT 'application'
    CHECK (credential_domain IN ('application', 'integration_system'));

ALTER TABLE enterprise_internal_request_nonce
    DROP CONSTRAINT IF EXISTS enterprise_internal_request_nonce_credential_id_fkey;

ALTER TABLE enterprise_internal_request_nonce
    DROP CONSTRAINT IF EXISTS enterprise_internal_request_nonce_pkey;

ALTER TABLE enterprise_internal_request_nonce
    ADD CONSTRAINT enterprise_internal_request_nonce_pkey
    PRIMARY KEY (credential_domain, credential_id, nonce);

CREATE OR REPLACE FUNCTION fn_internal_nonce_credential_guard() RETURNS trigger
    LANGUAGE plpgsql
    AS $$
BEGIN
    IF NEW.credential_domain = 'application' THEN
        IF NOT EXISTS (
            SELECT 1 FROM enterprise_application_credential c WHERE c.id = NEW.credential_id
        ) THEN
            RAISE EXCEPTION
                'nonce credential_id % not found in application domain', NEW.credential_id
                USING ERRCODE = '23503';
        END IF;
    ELSE
        IF NOT EXISTS (
            SELECT 1 FROM enterprise_integration_access_key k WHERE k.id = NEW.credential_id
        ) THEN
            RAISE EXCEPTION
                'nonce credential_id % not found in integration_system domain', NEW.credential_id
                USING ERRCODE = '23503';
        END IF;
    END IF;
    RETURN NEW;
END;
$$;

DROP TRIGGER IF EXISTS trg_internal_nonce_credential_guard
    ON enterprise_internal_request_nonce;

CREATE TRIGGER trg_internal_nonce_credential_guard
    BEFORE INSERT OR UPDATE ON enterprise_internal_request_nonce
    FOR EACH ROW EXECUTE FUNCTION fn_internal_nonce_credential_guard();

COMMENT ON COLUMN enterprise_internal_request_nonce.credential_domain IS
    'Credential domain of the anti-replay slot (ADR-01 §1.3 triple scope); '
    'application (ib_int_) and integration_system (ibs_) ids live in '
    'independent TSID namespaces and can never shadow each other';
