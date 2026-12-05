-- 00000304_directory_source_identity_keys.up.sql (BE04; PREP-02 A.2)
-- Explicit NULLS DISTINCT preserves pending rows and makes scope uniqueness visible in schema tooling.
SET lock_timeout = '5s';
SET statement_timeout = '15min';
LOCK TABLE enterprise_directory_organization_source,
    enterprise_directory_department_source,
    enterprise_directory_membership_source,
    enterprise_directory_department_member_source,
    enterprise_source_person,
    enterprise_external_identity
  IN ACCESS EXCLUSIVE MODE;

-- T3 drop child FKs still referencing old keys (real names from pg_constraint)
ALTER TABLE enterprise_directory_department_source
    DROP CONSTRAINT enterprise_directory_departme_application_id_organization__fkey;
ALTER TABLE enterprise_directory_membership_source
    DROP CONSTRAINT enterprise_directory_membersh_application_id_organization__fkey,
    DROP CONSTRAINT enterprise_directory_membersh_application_id_external_user_fkey;
ALTER TABLE enterprise_directory_department_member_source
    DROP CONSTRAINT enterprise_directory_departm_application_id_organization__fkey1;
ALTER TABLE enterprise_external_identity
    DROP CONSTRAINT fk_eei_source_person;

-- T4 old PK/UNIQUE swap (org source)
ALTER TABLE enterprise_directory_organization_source
    DROP CONSTRAINT enterprise_directory_organization_source_pkey,
    DROP CONSTRAINT enterprise_directory_organization_source_organization_id_key,
    DROP CONSTRAINT enterprise_directory_organiza_application_id_organization_i_key,
    ADD CONSTRAINT pk_edos_source PRIMARY KEY (source_kind, source_id, external_organization_id);
-- BE04: FK targets require a unique CONSTRAINT, not a bare unique index.
-- Explicit NULLS DISTINCT per ADR-02 (pending rows with NULL org do not occupy a slot).
ALTER TABLE enterprise_directory_organization_source
    ADD CONSTRAINT uq_edos_source_org
    UNIQUE NULLS DISTINCT (source_kind, source_id, organization_id);
-- dept source
ALTER TABLE enterprise_directory_department_source
    DROP CONSTRAINT enterprise_directory_department_source_pkey,
    DROP CONSTRAINT enterprise_directory_departme_application_id_organization_i_key,
    ADD CONSTRAINT pk_edds_source PRIMARY KEY (source_kind, source_id, organization_id, external_department_id),
    ADD CONSTRAINT uq_edds_source_dept UNIQUE (source_kind, source_id, organization_id, department_id);
-- membership
ALTER TABLE enterprise_directory_membership_source
    DROP CONSTRAINT enterprise_directory_membership_source_pkey,
    ADD CONSTRAINT pk_edms_source PRIMARY KEY (source_kind, source_id, organization_id, external_user_id);
-- dept_member
ALTER TABLE enterprise_directory_department_member_source
    DROP CONSTRAINT enterprise_directory_department_member_source_pkey,
    ADD CONSTRAINT pk_edmms_source PRIMARY KEY (source_kind, source_id, department_id, user_id);
-- source_person
ALTER TABLE enterprise_source_person
    DROP CONSTRAINT enterprise_source_person_pkey,
    DROP CONSTRAINT enterprise_source_person_application_id_user_id_key,
    DROP CONSTRAINT enterprise_source_person_application_id_external_user_id_us_key,
    ADD CONSTRAINT pk_eesp_source PRIMARY KEY (source_kind, source_id, external_user_id),
    ADD CONSTRAINT uq_eesp_source_user UNIQUE (source_kind, source_id, user_id),
    ADD CONSTRAINT uq_eesp_source_ext_user UNIQUE (source_kind, source_id, external_user_id, user_id);
-- eei
ALTER TABLE enterprise_external_identity
    DROP CONSTRAINT uq_eei_org_app_external,
    DROP CONSTRAINT uq_eei_org_app_user,
    ADD CONSTRAINT uq_eei_source_org_ext UNIQUE (organization_id, source_kind, source_id, external_user_id),
    ADD CONSTRAINT uq_eei_source_org_user UNIQUE (organization_id, source_kind, source_id, user_id);

CREATE INDEX i_directory_membership_person_v2
    ON enterprise_directory_membership_source (source_kind, source_id, external_user_id, status);
DROP INDEX i_directory_membership_person;

-- T5 re-key FKs
ALTER TABLE enterprise_directory_department_source
    ADD CONSTRAINT fk_edds_source_org FOREIGN KEY (source_kind, source_id, organization_id)
        REFERENCES enterprise_directory_organization_source (source_kind, source_id, organization_id)
        ON DELETE RESTRICT;
ALTER TABLE enterprise_directory_membership_source
    ADD CONSTRAINT fk_edms_source_org FOREIGN KEY (source_kind, source_id, organization_id)
        REFERENCES enterprise_directory_organization_source (source_kind, source_id, organization_id)
        ON DELETE RESTRICT,
    ADD CONSTRAINT fk_edms_source_person FOREIGN KEY (source_kind, source_id, external_user_id)
        REFERENCES enterprise_source_person (source_kind, source_id, external_user_id)
        ON DELETE RESTRICT;
ALTER TABLE enterprise_directory_department_member_source
    ADD CONSTRAINT fk_edmms_source_dept FOREIGN KEY (source_kind, source_id, organization_id, department_id)
        REFERENCES enterprise_directory_department_source
            (source_kind, source_id, organization_id, department_id) ON DELETE RESTRICT;
ALTER TABLE enterprise_external_identity
    ADD CONSTRAINT fk_eei_source_person_v2 FOREIGN KEY (source_kind, source_id, external_user_id, user_id)
        REFERENCES enterprise_source_person (source_kind, source_id, external_user_id, user_id)
        ON UPDATE RESTRICT ON DELETE RESTRICT;

-- The generated key and ck_*_source_fk already enforce attribution.
ALTER TABLE enterprise_directory_organization_source ALTER COLUMN application_id DROP NOT NULL;
ALTER TABLE enterprise_directory_department_source ALTER COLUMN application_id DROP NOT NULL;
ALTER TABLE enterprise_directory_membership_source ALTER COLUMN application_id DROP NOT NULL;
ALTER TABLE enterprise_directory_department_member_source ALTER COLUMN application_id DROP NOT NULL;
ALTER TABLE enterprise_source_person ALTER COLUMN application_id DROP NOT NULL;
ALTER TABLE enterprise_external_identity ALTER COLUMN application_id DROP NOT NULL;

-- The binding contract allows a system authorization without an expiry.
-- Preserve the old requirement for every Application source.
ALTER TABLE enterprise_directory_organization_source
    ALTER COLUMN authorization_expires_at DROP NOT NULL,
    ADD CONSTRAINT ck_edos_app_expiry CHECK (
        source_kind = 'integration_system' OR authorization_expires_at IS NOT NULL
    );

COMMENT ON COLUMN enterprise_directory_organization_source.application_id IS
    'Legacy application attribution; system-sourced rows are NULL; key is (source_kind, source_id)';
