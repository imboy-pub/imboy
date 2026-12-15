SET lock_timeout = '5s';
SET statement_timeout = '15min';

LOCK TABLE organization_department_member IN ACCESS EXCLUSIVE MODE;

DO $$
BEGIN
    IF EXISTS (SELECT 1 FROM organization_department_member WHERE admin_source_system_id IS NOT NULL) THEN
        RAISE EXCEPTION 'Rollback would convert source appointments into local appointments';
    END IF;
END;
$$;

DROP TRIGGER trg_odm_clear_admin_on_departure ON organization_member;
DROP FUNCTION fn_odm_clear_admin_on_departure();
ALTER TABLE organization_department_member DROP COLUMN admin_source_system_id;
