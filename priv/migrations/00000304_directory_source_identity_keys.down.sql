-- 00000304_directory_source_identity_keys.down.sql (BE04; PREP-02 B.2)
SET lock_timeout = '5s';
SET statement_timeout = '15min';
LOCK TABLE enterprise_directory_organization_source,
    enterprise_directory_department_source,
    enterprise_directory_membership_source,
    enterprise_directory_department_member_source,
    enterprise_source_person,
    enterprise_external_identity
  IN ACCESS EXCLUSIVE MODE;
DO $$
BEGIN
    IF EXISTS (SELECT 1 FROM enterprise_directory_organization_source
               WHERE source_kind <> 'application' OR source_id IS DISTINCT FROM application_id)
       OR EXISTS (SELECT 1 FROM enterprise_directory_department_source
                  WHERE source_kind <> 'application' OR source_id IS DISTINCT FROM application_id)
       OR EXISTS (SELECT 1 FROM enterprise_directory_membership_source
                  WHERE source_kind <> 'application' OR source_id IS DISTINCT FROM application_id)
       OR EXISTS (SELECT 1 FROM enterprise_directory_department_member_source
                  WHERE source_kind <> 'application' OR source_id IS DISTINCT FROM application_id)
       OR EXISTS (SELECT 1 FROM enterprise_source_person
                  WHERE source_kind <> 'application' OR source_id IS DISTINCT FROM application_id)
       OR EXISTS (SELECT 1 FROM enterprise_external_identity
                  WHERE source_kind <> 'application' OR source_id IS DISTINCT FROM application_id)
    THEN
        RAISE EXCEPTION 'cannot roll back directory source identities with integration-sourced rows'
            USING ERRCODE = '23514';
    END IF;
END $$;

-- reverse T6
ALTER TABLE enterprise_directory_organization_source
    DROP CONSTRAINT ck_edos_app_expiry,
    ALTER COLUMN authorization_expires_at SET NOT NULL;

ALTER TABLE enterprise_directory_organization_source
    ALTER COLUMN application_id SET NOT NULL;
ALTER TABLE enterprise_source_person
    ALTER COLUMN application_id SET NOT NULL;
ALTER TABLE enterprise_directory_department_source
    ALTER COLUMN application_id SET NOT NULL;
ALTER TABLE enterprise_directory_membership_source
    ALTER COLUMN application_id SET NOT NULL;
ALTER TABLE enterprise_directory_department_member_source
    ALTER COLUMN application_id SET NOT NULL;
ALTER TABLE enterprise_external_identity
    ALTER COLUMN application_id SET NOT NULL;

-- reverse T5 (drop new-key FKs)
ALTER TABLE enterprise_directory_department_source DROP CONSTRAINT fk_edds_source_org;
ALTER TABLE enterprise_directory_membership_source
    DROP CONSTRAINT fk_edms_source_org,
    DROP CONSTRAINT fk_edms_source_person;
ALTER TABLE enterprise_directory_department_member_source DROP CONSTRAINT fk_edmms_source_dept;
ALTER TABLE enterprise_external_identity DROP CONSTRAINT fk_eei_source_person_v2;

-- reverse T4 (drop new keys, rebuild old keys)
-- The up migration adds uq_edos_source_org as a table constraint.
ALTER TABLE enterprise_directory_organization_source
    DROP CONSTRAINT pk_edos_source,
    DROP CONSTRAINT uq_edos_source_org;
ALTER TABLE enterprise_directory_organization_source
    ADD CONSTRAINT enterprise_directory_organization_source_pkey
        PRIMARY KEY (application_id, external_organization_id),
    ADD CONSTRAINT enterprise_directory_organization_source_organization_id_key
        UNIQUE (organization_id),
    ADD CONSTRAINT enterprise_directory_organiza_application_id_organization_i_key
        UNIQUE (application_id, organization_id);
ALTER TABLE enterprise_directory_department_source
    DROP CONSTRAINT pk_edds_source,
    DROP CONSTRAINT uq_edds_source_dept,
    ADD CONSTRAINT enterprise_directory_department_source_pkey
        PRIMARY KEY (application_id, organization_id, external_department_id),
    ADD CONSTRAINT enterprise_directory_departme_application_id_organization_i_key
        UNIQUE (application_id, organization_id, department_id);
ALTER TABLE enterprise_directory_membership_source
    DROP CONSTRAINT pk_edms_source,
    ADD CONSTRAINT enterprise_directory_membership_source_pkey
        PRIMARY KEY (application_id, organization_id, external_user_id);
ALTER TABLE enterprise_directory_department_member_source
    DROP CONSTRAINT pk_edmms_source,
    ADD CONSTRAINT enterprise_directory_department_member_source_pkey
        PRIMARY KEY (application_id, department_id, user_id);
ALTER TABLE enterprise_source_person
    DROP CONSTRAINT pk_eesp_source,
    DROP CONSTRAINT uq_eesp_source_user,
    DROP CONSTRAINT uq_eesp_source_ext_user,
    ADD CONSTRAINT enterprise_source_person_pkey
        PRIMARY KEY (application_id, external_user_id),
    ADD CONSTRAINT enterprise_source_person_application_id_user_id_key
        UNIQUE (application_id, user_id),
    ADD CONSTRAINT enterprise_source_person_application_id_external_user_id_us_key
        UNIQUE (application_id, external_user_id, user_id);
ALTER TABLE enterprise_external_identity
    DROP CONSTRAINT uq_eei_source_org_ext,
    DROP CONSTRAINT uq_eei_source_org_user,
    ADD CONSTRAINT uq_eei_org_app_external
        UNIQUE (organization_id, application_id, external_user_id),
    ADD CONSTRAINT uq_eei_org_app_user
        UNIQUE (organization_id, application_id, user_id);

CREATE INDEX i_directory_membership_person
    ON enterprise_directory_membership_source(application_id, external_user_id, status);
DROP INDEX i_directory_membership_person_v2;

-- reverse T3 (re-hang old composite FKs)
ALTER TABLE enterprise_directory_department_source
    ADD CONSTRAINT enterprise_directory_departme_application_id_organization__fkey
        FOREIGN KEY (application_id, organization_id)
        REFERENCES enterprise_directory_organization_source(application_id, organization_id)
        ON DELETE RESTRICT;
ALTER TABLE enterprise_directory_membership_source
    ADD CONSTRAINT enterprise_directory_membersh_application_id_organization__fkey
        FOREIGN KEY (application_id, organization_id)
        REFERENCES enterprise_directory_organization_source(application_id, organization_id)
        ON DELETE RESTRICT,
    ADD CONSTRAINT enterprise_directory_membersh_application_id_external_user_fkey
        FOREIGN KEY (application_id, external_user_id)
        REFERENCES enterprise_source_person(application_id, external_user_id)
        ON DELETE RESTRICT;
ALTER TABLE enterprise_directory_department_member_source
    ADD CONSTRAINT enterprise_directory_departm_application_id_organization__fkey1
        FOREIGN KEY (application_id, organization_id, department_id)
        REFERENCES enterprise_directory_department_source(application_id, organization_id, department_id)
        ON DELETE RESTRICT;
ALTER TABLE enterprise_external_identity
    ADD CONSTRAINT fk_eei_source_person
        FOREIGN KEY (application_id, external_user_id, user_id)
        REFERENCES enterprise_source_person(application_id, external_user_id, user_id)
        ON UPDATE RESTRICT ON DELETE RESTRICT;

-- reverse T2
