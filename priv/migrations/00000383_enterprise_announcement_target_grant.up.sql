SET lock_timeout = '5s';
SET statement_timeout = '15min';

CREATE TABLE public.enterprise_announcement_target_grant (
    system_id bigint NOT NULL,
    organization_id bigint NOT NULL,
    target_type text NOT NULL CHECK (target_type IN ('group','channel','organization')),
    target_id bigint NOT NULL CHECK (target_id > 0),
    PRIMARY KEY (system_id, organization_id, target_type, target_id),
    FOREIGN KEY (system_id, organization_id)
        REFERENCES public.enterprise_integration_org_binding (system_id, organization_id)
        ON DELETE RESTRICT,
    CHECK (target_type <> 'organization' OR target_id = organization_id)
);
