-- Existing department administrators are local appointments (NULL source).
SET lock_timeout = '5s';
SET statement_timeout = '15min';

ALTER TABLE organization_department_member
    ADD COLUMN admin_source_system_id bigint,
    ADD CONSTRAINT ck_odm_admin_source CHECK (is_admin OR admin_source_system_id IS NULL),
    ADD CONSTRAINT fk_odm_admin_source FOREIGN KEY (admin_source_system_id, organization_id)
        REFERENCES enterprise_integration_org_binding(system_id, organization_id)
        ON DELETE RESTRICT;

CREATE INDEX i_odm_admin_source
    ON organization_department_member (admin_source_system_id, organization_id)
    WHERE admin_source_system_id IS NOT NULL;

COMMENT ON COLUMN organization_department_member.admin_source_system_id IS
    'Source of this directory appointment. NULL on an administrator denotes a local appointment.';

-- Preserve department membership facts but revoke appointments at terminal departure.
CREATE FUNCTION fn_odm_clear_admin_on_departure() RETURNS trigger LANGUAGE plpgsql AS $$
BEGIN
    UPDATE organization_department_member
       SET is_admin = false, admin_source_system_id = NULL, updated_at = CURRENT_TIMESTAMP
     WHERE organization_id = NEW.organization_id AND user_id = NEW.user_id
       AND admin_source_system_id IS NOT NULL;
    RETURN NEW;
END;
$$;

CREATE TRIGGER trg_odm_clear_admin_on_departure
    AFTER UPDATE OF status ON organization_member
    FOR EACH ROW WHEN (NEW.status = 'removed' AND OLD.status IS DISTINCT FROM NEW.status)
    EXECUTE FUNCTION fn_odm_clear_admin_on_departure();
