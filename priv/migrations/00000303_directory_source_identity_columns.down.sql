SET lock_timeout = '5s';
SET statement_timeout = '15min';

-- Run the entire 305 / 304 / 303 down chain during the same write freeze.

ALTER TABLE enterprise_directory_organization_source
    DROP CONSTRAINT ck_edos_source_fk,
    DROP CONSTRAINT fk_edos_src_system,
    DROP COLUMN source_kind,
    DROP COLUMN source_id,
    DROP COLUMN integration_system_id;

ALTER TABLE enterprise_directory_department_source
    DROP CONSTRAINT ck_edds_source_fk,
    DROP CONSTRAINT fk_edds_src_system,
    DROP CONSTRAINT fk_edds_src_application,
    DROP COLUMN source_kind,
    DROP COLUMN source_id,
    DROP COLUMN integration_system_id;

ALTER TABLE enterprise_directory_membership_source
    DROP CONSTRAINT ck_edms_source_fk,
    DROP CONSTRAINT fk_edms_src_system,
    DROP CONSTRAINT fk_edms_src_application,
    DROP COLUMN source_kind,
    DROP COLUMN source_id,
    DROP COLUMN integration_system_id;

ALTER TABLE enterprise_directory_department_member_source
    DROP CONSTRAINT ck_edmms_source_fk,
    DROP CONSTRAINT fk_edmms_src_system,
    DROP CONSTRAINT fk_edmms_src_application,
    DROP COLUMN source_kind,
    DROP COLUMN source_id,
    DROP COLUMN integration_system_id;

ALTER TABLE enterprise_source_person
    DROP CONSTRAINT ck_eesp_source_fk,
    DROP CONSTRAINT fk_eesp_src_system,
    DROP COLUMN source_kind,
    DROP COLUMN source_id,
    DROP COLUMN integration_system_id;

ALTER TABLE enterprise_external_identity
    DROP CONSTRAINT ck_eei_source_fk,
    DROP CONSTRAINT fk_eei_src_system,
    DROP COLUMN source_kind,
    DROP COLUMN source_id,
    DROP COLUMN integration_system_id;
