-- 00000305_directory_source_identity_guards.up.sql (BE04; PREP-02 A.3)
SET lock_timeout = '5s';
SET statement_timeout = '15min';

-- Hold the binding table before replacing triggers and copying confirmations.
LOCK TABLE enterprise_integration_org_binding IN SHARE ROW EXCLUSIVE MODE;


-- V1 directory source guard (177:90-124 rebuilt with new key immutability)
DROP TRIGGER trg_directory_organization_version ON enterprise_directory_organization_source;
DROP TRIGGER trg_directory_department_version   ON enterprise_directory_department_source;
DROP TRIGGER trg_directory_membership_version   ON enterprise_directory_membership_source;
DROP FUNCTION fn_enterprise_directory_source_version_guard();
CREATE FUNCTION fn_enterprise_directory_source_version_guard() RETURNS trigger LANGUAGE plpgsql AS $$
DECLARE
    new_kind text := CASE WHEN NEW.application_id IS NOT NULL THEN 'application' ELSE 'integration_system' END;
    new_source bigint := COALESCE(NEW.application_id, NEW.integration_system_id);
BEGIN
    IF (new_kind, new_source) IS DISTINCT FROM (OLD.source_kind, OLD.source_id) THEN
        RAISE EXCEPTION 'directory source is immutable' USING ERRCODE = '23514';
    END IF;
    IF TG_TABLE_NAME = 'enterprise_directory_organization_source' THEN
        IF NEW.external_organization_id IS DISTINCT FROM OLD.external_organization_id OR
           (OLD.organization_id IS NOT NULL AND NEW.organization_id IS DISTINCT FROM OLD.organization_id) OR
           (OLD.bootstrap_grant_id IS NOT NULL AND NEW.bootstrap_grant_id IS DISTINCT FROM OLD.bootstrap_grant_id) THEN
            RAISE EXCEPTION 'directory organization mapping is immutable' USING ERRCODE = '23514';
        END IF;
    ELSIF TG_TABLE_NAME = 'enterprise_directory_department_source' THEN
        IF (NEW.organization_id, NEW.external_department_id, NEW.department_id) IS DISTINCT FROM
           (OLD.organization_id, OLD.external_department_id, OLD.department_id) THEN
            RAISE EXCEPTION 'directory department mapping is immutable' USING ERRCODE = '23514';
        END IF;
    ELSE
        IF (NEW.organization_id, NEW.external_user_id) IS DISTINCT FROM
           (OLD.organization_id, OLD.external_user_id) THEN
            RAISE EXCEPTION 'directory membership key is immutable' USING ERRCODE = '23514';
        END IF;
    END IF;
    IF NEW.source_version < OLD.source_version OR
       (NEW.source_version = OLD.source_version AND NEW.payload_digest IS DISTINCT FROM OLD.payload_digest) THEN
        RAISE EXCEPTION 'directory source version conflict' USING ERRCODE = '23514';
    END IF;
    RETURN NEW;
END $$;
CREATE TRIGGER trg_directory_organization_version BEFORE UPDATE
    ON enterprise_directory_organization_source FOR EACH ROW
    EXECUTE FUNCTION fn_enterprise_directory_source_version_guard();
CREATE TRIGGER trg_directory_department_version BEFORE UPDATE
    ON enterprise_directory_department_source FOR EACH ROW
    EXECUTE FUNCTION fn_enterprise_directory_source_version_guard();
CREATE TRIGGER trg_directory_membership_version BEFORE UPDATE
    ON enterprise_directory_membership_source FOR EACH ROW
    EXECUTE FUNCTION fn_enterprise_directory_source_version_guard();

-- V2 person guard (176:36-83 with :39-41 key predicate replaced)
DROP TRIGGER trg_enterprise_source_person_guard ON enterprise_source_person;
DROP FUNCTION fn_enterprise_source_person_guard();
CREATE FUNCTION fn_enterprise_source_person_guard() RETURNS trigger LANGUAGE plpgsql AS $$
DECLARE
    new_kind text := CASE WHEN NEW.application_id IS NOT NULL THEN 'application' ELSE 'integration_system' END;
    new_source bigint := COALESCE(NEW.application_id, NEW.integration_system_id);
BEGIN
    IF TG_OP = 'UPDATE' THEN
        IF (new_kind, new_source, NEW.external_user_id) IS DISTINCT FROM
           (OLD.source_kind, OLD.source_id, OLD.external_user_id) THEN
            RAISE EXCEPTION 'source identity key is immutable' USING ERRCODE = '23514';
        END IF;
        IF OLD.binding_retired AND (NOT NEW.binding_retired OR NEW.user_id IS NOT NULL
            OR NEW.status IS DISTINCT FROM OLD.status
            OR NEW.display_name IS DISTINCT FROM OLD.display_name
            OR NEW.source_version IS DISTINCT FROM OLD.source_version) THEN
            RAISE EXCEPTION 'deleted account binding cannot be reused' USING ERRCODE = '23514';
        END IF;
        IF OLD.user_id IS NOT NULL AND NEW.user_id IS DISTINCT FROM OLD.user_id THEN
            -- Only the user FK's deletion action may retire the association.
            IF NEW.user_id IS NULL AND NOT EXISTS (SELECT 1 FROM "user" WHERE id = OLD.user_id) THEN
                NEW.binding_retired := true;
                NEW.status := 'removed';
                NEW.updated_at := CURRENT_TIMESTAMP;
            ELSE
                RAISE EXCEPTION 'source identity cannot be rebound' USING ERRCODE = '23514';
            END IF;
        END IF;
        IF NEW.source_version < OLD.source_version OR
           (NEW.source_version = OLD.source_version AND
            (NEW.display_name IS DISTINCT FROM OLD.display_name OR
             NEW.status IS DISTINCT FROM OLD.status) AND NOT NEW.binding_retired) THEN
            RAISE EXCEPTION 'source version must advance for imported changes' USING ERRCODE = '23514';
        END IF;
    END IF;
    IF TG_OP = 'UPDATE' AND NEW.user_id IS NOT NULL AND NEW.status = 'removed' AND
       OLD.user_id IS NULL THEN
        RAISE EXCEPTION 'removed source identity cannot be claimed' USING ERRCODE = '23514';
    END IF;
    IF NEW.user_id IS NOT NULL AND
       (TG_OP = 'INSERT' OR OLD.user_id IS NULL) THEN
        PERFORM 1 FROM "user" WHERE id = NEW.user_id AND account_type = 0 AND status = 1
            FOR SHARE;
        IF NOT FOUND THEN
            RAISE EXCEPTION 'source identity requires an active Human account' USING ERRCODE = '23514';
        END IF;
    END IF;
    RETURN NEW;
END $$;
CREATE TRIGGER trg_enterprise_source_person_guard
    BEFORE INSERT OR UPDATE ON enterprise_source_person
    FOR EACH ROW EXECUTE FUNCTION fn_enterprise_source_person_guard();

-- V3 Keep both the external-identity key and its propagation scoped to the same source.
DROP TRIGGER trg_enterprise_external_identity_source ON enterprise_external_identity;
DROP FUNCTION fn_enterprise_external_identity_source();
CREATE FUNCTION fn_enterprise_external_identity_source() RETURNS trigger LANGUAGE plpgsql AS $$
DECLARE
    new_kind text := CASE WHEN NEW.application_id IS NOT NULL THEN 'application' ELSE 'integration_system' END;
    new_source bigint := COALESCE(NEW.application_id, NEW.integration_system_id);
BEGIN
    IF TG_OP = 'UPDATE' AND
       (new_kind, new_source) IS DISTINCT FROM (OLD.source_kind, OLD.source_id) THEN
        RAISE EXCEPTION 'external identity source is immutable' USING ERRCODE = '23514';
    END IF;
    IF TG_OP = 'INSERT' AND EXISTS (
        SELECT 1 FROM enterprise_external_identity
        WHERE organization_id IS NOT DISTINCT FROM NEW.organization_id
            AND source_kind = new_kind AND source_id = new_source
            AND external_user_id = NEW.external_user_id
            AND user_id <> NEW.user_id
    ) THEN
        RETURN NEW;
    END IF;
    INSERT INTO enterprise_source_person
        (application_id, integration_system_id, external_user_id, user_id, status, created_at, updated_at)
    SELECT NEW.application_id, NEW.integration_system_id, NEW.external_user_id, NEW.user_id, 'active',
        NEW.created_at, COALESCE(NEW.updated_at, NEW.created_at)
    WHERE NOT EXISTS (SELECT 1 FROM enterprise_source_person
        WHERE source_kind = new_kind AND source_id = new_source
            AND external_user_id = NEW.external_user_id)
    ON CONFLICT (source_kind, source_id, external_user_id) DO NOTHING;
    UPDATE enterprise_source_person AS p SET user_id = NEW.user_id
    WHERE p.source_kind = new_kind AND p.source_id = new_source
        AND p.external_user_id = NEW.external_user_id
        AND (p.user_id IS NULL OR p.user_id = NEW.user_id)
        AND NOT p.binding_retired
        AND (p.status = 'active' OR NEW.status = 'removed' AND p.user_id = NEW.user_id);
    IF NOT FOUND THEN
        RAISE EXCEPTION 'source identity cannot be claimed or restored'
            USING ERRCODE = '23514', CONSTRAINT = 'ck_eei_source_identity_conflict';
    END IF;
    RETURN NEW;
END $$;
CREATE TRIGGER trg_enterprise_external_identity_source
    BEFORE INSERT OR UPDATE ON enterprise_external_identity
    FOR EACH ROW EXECUTE FUNCTION fn_enterprise_external_identity_source();

-- Materialize only trusted confirmations recorded by the earlier BE02
-- lifecycle. Later confirmations use the same projection in their transaction.
INSERT INTO enterprise_directory_organization_source (
    integration_system_id, external_organization_id, organization_id,
    confirmed_owner_user_id, enabled, authorization_expires_at, configured_by_adm_user_id
)
SELECT system_id, external_organization_id, organization_id,
    confirmed_owner_user_id, enabled AND revoked_at IS NULL,
    authorization_expires_at, configured_by_adm_user_id
FROM enterprise_integration_org_binding
WHERE confirmed_at IS NOT NULL AND confirmed_owner_user_id IS NOT NULL
    AND organization_id IS NOT NULL;
