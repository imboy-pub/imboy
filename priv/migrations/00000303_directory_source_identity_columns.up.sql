SET lock_timeout = '5s';
SET statement_timeout = '15min';

-- The two FK inputs are mutually exclusive. Stored keys derive from the
-- validated FK inputs, including existing Application rows.

ALTER TABLE enterprise_directory_organization_source
    ADD COLUMN integration_system_id bigint,
    ADD COLUMN source_kind text GENERATED ALWAYS AS (
        CASE WHEN application_id IS NOT NULL THEN 'application' ELSE 'integration_system' END
    ) STORED NOT NULL,
    ADD COLUMN source_id bigint GENERATED ALWAYS AS (
        COALESCE(application_id, integration_system_id)
    ) STORED NOT NULL,
    ADD CONSTRAINT ck_edos_source_fk CHECK (
        num_nonnulls(application_id, integration_system_id) = 1 AND source_id > 0
    ),
    ADD CONSTRAINT fk_edos_src_system FOREIGN KEY (integration_system_id)
        REFERENCES enterprise_integration_system(id) ON DELETE RESTRICT;

ALTER TABLE enterprise_directory_department_source
    ADD COLUMN integration_system_id bigint,
    ADD COLUMN source_kind text GENERATED ALWAYS AS (
        CASE WHEN application_id IS NOT NULL THEN 'application' ELSE 'integration_system' END
    ) STORED NOT NULL,
    ADD COLUMN source_id bigint GENERATED ALWAYS AS (
        COALESCE(application_id, integration_system_id)
    ) STORED NOT NULL,
    ADD CONSTRAINT ck_edds_source_fk CHECK (
        num_nonnulls(application_id, integration_system_id) = 1 AND source_id > 0
    ),
    ADD CONSTRAINT fk_edds_src_system FOREIGN KEY (integration_system_id)
        REFERENCES enterprise_integration_system(id) ON DELETE RESTRICT,
    ADD CONSTRAINT fk_edds_src_application FOREIGN KEY (application_id)
        REFERENCES enterprise_application(id) ON DELETE RESTRICT;

ALTER TABLE enterprise_directory_membership_source
    ADD COLUMN integration_system_id bigint,
    ADD COLUMN source_kind text GENERATED ALWAYS AS (
        CASE WHEN application_id IS NOT NULL THEN 'application' ELSE 'integration_system' END
    ) STORED NOT NULL,
    ADD COLUMN source_id bigint GENERATED ALWAYS AS (
        COALESCE(application_id, integration_system_id)
    ) STORED NOT NULL,
    ADD CONSTRAINT ck_edms_source_fk CHECK (
        num_nonnulls(application_id, integration_system_id) = 1 AND source_id > 0
    ),
    ADD CONSTRAINT fk_edms_src_system FOREIGN KEY (integration_system_id)
        REFERENCES enterprise_integration_system(id) ON DELETE RESTRICT,
    ADD CONSTRAINT fk_edms_src_application FOREIGN KEY (application_id)
        REFERENCES enterprise_application(id) ON DELETE RESTRICT;

ALTER TABLE enterprise_directory_department_member_source
    ADD COLUMN integration_system_id bigint,
    ADD COLUMN source_kind text GENERATED ALWAYS AS (
        CASE WHEN application_id IS NOT NULL THEN 'application' ELSE 'integration_system' END
    ) STORED NOT NULL,
    ADD COLUMN source_id bigint GENERATED ALWAYS AS (
        COALESCE(application_id, integration_system_id)
    ) STORED NOT NULL,
    ADD CONSTRAINT ck_edmms_source_fk CHECK (
        num_nonnulls(application_id, integration_system_id) = 1 AND source_id > 0
    ),
    ADD CONSTRAINT fk_edmms_src_system FOREIGN KEY (integration_system_id)
        REFERENCES enterprise_integration_system(id) ON DELETE RESTRICT,
    ADD CONSTRAINT fk_edmms_src_application FOREIGN KEY (application_id)
        REFERENCES enterprise_application(id) ON DELETE RESTRICT;

ALTER TABLE enterprise_source_person
    ADD COLUMN integration_system_id bigint,
    ADD COLUMN source_kind text GENERATED ALWAYS AS (
        CASE WHEN application_id IS NOT NULL THEN 'application' ELSE 'integration_system' END
    ) STORED NOT NULL,
    ADD COLUMN source_id bigint GENERATED ALWAYS AS (
        COALESCE(application_id, integration_system_id)
    ) STORED NOT NULL,
    ADD CONSTRAINT ck_eesp_source_fk CHECK (
        num_nonnulls(application_id, integration_system_id) = 1 AND source_id > 0
    ),
    ADD CONSTRAINT fk_eesp_src_system FOREIGN KEY (integration_system_id)
        REFERENCES enterprise_integration_system(id) ON DELETE RESTRICT;

ALTER TABLE enterprise_external_identity
    ADD COLUMN integration_system_id bigint,
    ADD COLUMN source_kind text GENERATED ALWAYS AS (
        CASE WHEN application_id IS NOT NULL THEN 'application' ELSE 'integration_system' END
    ) STORED NOT NULL,
    ADD COLUMN source_id bigint GENERATED ALWAYS AS (
        COALESCE(application_id, integration_system_id)
    ) STORED NOT NULL,
    ADD CONSTRAINT ck_eei_source_fk CHECK (
        num_nonnulls(application_id, integration_system_id) = 1 AND source_id > 0
    ),
    ADD CONSTRAINT fk_eei_src_system FOREIGN KEY (integration_system_id)
        REFERENCES enterprise_integration_system(id) ON DELETE RESTRICT;
