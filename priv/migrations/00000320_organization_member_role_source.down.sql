-- 00000320_organization_member_role_source.down.sql
-- Exact inverse of the up migration (D-16): dropping the ledger and pending
-- links discards only information introduced by this migration; pre-migration
-- behaviour is restored once the attribution columns are gone.
SET lock_timeout = '5s';
SET statement_timeout = '15min';

DROP TABLE IF EXISTS public.enterprise_directory_pending_link;
DROP TABLE IF EXISTS public.organization_member_role_grant;

ALTER TABLE public.enterprise_directory_membership_source
    DROP CONSTRAINT IF EXISTS ck_edms_role,
    DROP COLUMN IF EXISTS role;

ALTER TABLE public.organization_member
    DROP CONSTRAINT IF EXISTS ck_om_role_source_pair,
    DROP CONSTRAINT IF EXISTS ck_om_role_source_kind,
    DROP COLUMN IF EXISTS role_source_id,
    DROP COLUMN IF EXISTS role_source_kind;
