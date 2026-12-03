-- BE03 down: restore the App-only nonce table shape (00000209).
-- Fail-closed convergence: integration_system rows are deleted first (the
-- table is a short-lived replay window; production rollback plans its own
-- drain window per the 00000144 down precedent). After this down, the ibs_
-- domain degrades to {error, security_gate_closed} at nonce reservation
-- (deny-by-default); the App (ib_int_) domain is restored byte-identically.
-- erlang_migrate supplies the transaction; do not add BEGIN/COMMIT here.
SET lock_timeout = '5s';
SET statement_timeout = '15min';

DROP TRIGGER IF EXISTS trg_internal_nonce_credential_guard
    ON enterprise_internal_request_nonce;

DROP FUNCTION IF EXISTS fn_internal_nonce_credential_guard();

DELETE FROM enterprise_internal_request_nonce
    WHERE credential_domain <> 'application';

ALTER TABLE enterprise_internal_request_nonce
    DROP CONSTRAINT IF EXISTS enterprise_internal_request_nonce_pkey;

ALTER TABLE enterprise_internal_request_nonce
    ADD CONSTRAINT enterprise_internal_request_nonce_pkey
    PRIMARY KEY (credential_id, nonce);

ALTER TABLE enterprise_internal_request_nonce
    DROP COLUMN IF EXISTS credential_domain;

ALTER TABLE enterprise_internal_request_nonce
    ADD CONSTRAINT enterprise_internal_request_nonce_credential_id_fkey
    FOREIGN KEY (credential_id) REFERENCES enterprise_application_credential(id);
