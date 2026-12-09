-- 00000320_organization_member_role_source.up.sql (OA Zero-Touch V2 / P06)
-- D-05/D-16: structured role attribution on organization_member + multi-source
-- grant ledger, and the D-17 C-state pending-link bridge table.
--
-- role_source_kind/role_source_id are the *projection* attribution of the
-- effective role. (NULL,NULL) must stay legal: owner rows, plain member rows
-- written by not-yet-migrated local call sites, and the 00000113 owner-sync
-- trigger all produce it. ('local',NULL) is the anti-resurrection marker for
-- local governance decisions; source-shaped attribution always carries the
-- source id so a revoke can match its own grant exactly.
SET lock_timeout = '5s';
SET statement_timeout = '15min';

ALTER TABLE public.organization_member
    ADD COLUMN role_source_kind text,
    ADD COLUMN role_source_id bigint,
    ADD CONSTRAINT ck_om_role_source_kind CHECK (
        role_source_kind IS NULL
        OR role_source_kind IN ('local', 'application', 'integration_system')
    ),
    ADD CONSTRAINT ck_om_role_source_pair CHECK (
        (role_source_kind IS NULL AND role_source_id IS NULL)
        OR (role_source_kind = 'local' AND role_source_id IS NULL)
        OR (role_source_kind IN ('application', 'integration_system') AND role_source_id IS NOT NULL)
    );

-- Pre-migration admins were granted by local governance (admin console) and
-- carry no source evidence. Backfilling them as 'local' keeps every directory
-- source from silently revoking or re-attributing them (D-05 anti-resurrection).
UPDATE public.organization_member
   SET role_source_kind = 'local'
 WHERE role = 'admin'
   AND role_source_kind IS NULL;

ALTER TABLE public.enterprise_directory_membership_source
    ADD COLUMN role text NOT NULL DEFAULT 'member',
    ADD CONSTRAINT ck_edms_role CHECK (role IN ('member', 'admin'));

-- Multi-source admin grants: append-only facts; role_source_* above is only the
-- projection of the effective grant. Active-row partial uniqueness makes the
-- "grant this source" upsert idempotent under concurrency.
CREATE TABLE public.organization_member_role_grant (
    id bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
    organization_id bigint NOT NULL,
    user_id bigint NOT NULL,
    role text NOT NULL DEFAULT 'admin',
    source_kind text NOT NULL,
    source_id bigint NOT NULL,
    granted_at timestamptz NOT NULL DEFAULT clock_timestamp(),
    granted_by bigint,
    revoked_at timestamptz,
    revoked_reason text,
    CONSTRAINT ck_omrg_role CHECK (role IN ('admin')),
    CONSTRAINT ck_omrg_source_kind CHECK (source_kind IN ('application', 'integration_system')),
    CONSTRAINT ck_omrg_source_id CHECK (source_id > 0),
    CONSTRAINT ck_omrg_revoke_pair CHECK (revoked_at IS NOT NULL OR revoked_reason IS NULL),
    CONSTRAINT fk_omrg_member FOREIGN KEY (organization_id, user_id)
        REFERENCES public.organization_member (organization_id, user_id) ON DELETE CASCADE
);

CREATE UNIQUE INDEX uq_omrg_active_grant
    ON public.organization_member_role_grant (organization_id, user_id, source_kind, source_id)
    WHERE revoked_at IS NULL;

-- Deterministic transfer ordering key (D-05): (granted_at, source_kind, source_id).
CREATE INDEX i_omrg_active_transfer
    ON public.organization_member_role_grant
       (organization_id, user_id, granted_at, source_kind, source_id)
    WHERE revoked_at IS NULL;

-- D-17 bridge: OA asserts ext_id<->user pairing (zero authorization effect by
-- itself); the employee's own SMS login consumes it into a real claim. Active
-- rows are unique per (source, ext_id) and per (source, user_id) so repeated
-- provisioning refreshes one row instead of racing duplicates.
CREATE TABLE public.enterprise_directory_pending_link (
    id bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
    source_kind text NOT NULL,
    source_id bigint NOT NULL,
    external_user_id text NOT NULL,
    user_id bigint NOT NULL REFERENCES public."user" (id) ON DELETE CASCADE,
    mobile_canonical text NOT NULL,
    requested_at timestamptz NOT NULL DEFAULT clock_timestamp(),
    expires_at timestamptz NOT NULL,
    consumed_at timestamptz,
    consume_status text NOT NULL DEFAULT 'pending',
    CONSTRAINT ck_edpl_source_kind CHECK (source_kind IN ('application', 'integration_system')),
    CONSTRAINT ck_edpl_source_id CHECK (source_id > 0),
    CONSTRAINT ck_edpl_external_user_id CHECK (length(external_user_id) BETWEEN 1 AND 256),
    CONSTRAINT ck_edpl_mobile CHECK (length(mobile_canonical) > 0),
    CONSTRAINT ck_edpl_consume_status CHECK (consume_status IN ('pending', 'consumed')),
    CONSTRAINT ck_edpl_consume_pair CHECK (
        (consumed_at IS NULL AND consume_status = 'pending')
        OR (consumed_at IS NOT NULL AND consume_status = 'consumed')
    )
);

CREATE UNIQUE INDEX uq_edpl_active_person
    ON public.enterprise_directory_pending_link (source_kind, source_id, external_user_id)
    WHERE consumed_at IS NULL;

CREATE UNIQUE INDEX uq_edpl_active_user
    ON public.enterprise_directory_pending_link (source_kind, source_id, user_id)
    WHERE consumed_at IS NULL;

CREATE INDEX i_edpl_active_user
    ON public.enterprise_directory_pending_link (user_id)
    WHERE consumed_at IS NULL;

GRANT SELECT, INSERT, UPDATE ON public.organization_member_role_grant TO v5_app_runtime;
GRANT SELECT, INSERT, UPDATE ON public.enterprise_directory_pending_link TO v5_app_runtime;
