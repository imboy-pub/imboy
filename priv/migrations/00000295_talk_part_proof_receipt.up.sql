-- V3 (B01 freeze §7 gate 4 / B09): talk-record legacy source-part SHA-256
-- proof receipts. Historical parts uploaded before the direct-v1 ledger have
-- no WINNER attempt proof; the Edge used to verify streamed bytes per request
-- (hash_equals). With Edge retirement the proof moves to a bounded worker:
-- this table is the receipt, the mint path fail-closes without it.
-- Expand-only: new table + role/functions; no change to existing tables.
DO $$
BEGIN
    IF NOT EXISTS (SELECT 1 FROM pg_roles WHERE rolname='imboy_talk_proof_worker') THEN
        CREATE ROLE imboy_talk_proof_worker NOLOGIN NOINHERIT;
    END IF;
    IF EXISTS (SELECT 1 FROM pg_roles WHERE rolname='imboy_talk_proof_worker'
               AND (rolcanlogin OR rolsuper OR rolcreatedb OR rolcreaterole
                    OR rolreplication OR rolbypassrls OR rolinherit))
       OR EXISTS (SELECT 1 FROM pg_roles x WHERE x.rolname IN ('v5_app_runtime','v5_worker','v5_proof')
                  AND pg_has_role(x.oid,'imboy_talk_proof_worker','MEMBER')) THEN
        RAISE EXCEPTION 'unsafe talk proof worker role' USING ERRCODE='23510';
    END IF;
END $$;

CREATE TABLE public.attachment_talk_part_proof (
    object_key text PRIMARY KEY,
    sha256 text NOT NULL CHECK (sha256 ~ '^[0-9a-f]{64}$'),
    size bigint NOT NULL CHECK (size > 0),
    worker_run uuid NOT NULL,
    verified_at timestamptz NOT NULL DEFAULT clock_timestamp()
);
REVOKE ALL ON public.attachment_talk_part_proof
    FROM PUBLIC, v5_app_runtime, v5_worker, v5_proof, imboy_talk_proof_worker;
GRANT SELECT ON public.attachment_talk_part_proof TO v5_worker, v5_app_runtime;

-- Only the bounded worker may publish a receipt. Caller must have verified
-- the exact physical object bytes before calling; re-verification of the same
-- digest is idempotent (matched row returns true), mismatch is refused.
CREATE FUNCTION public.fn_talk_part_proof_record(
    p_object_key text, p_sha256 text, p_size bigint, p_run uuid
) RETURNS boolean
LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog, public AS $$
BEGIN
    IF coalesce(p_object_key,'')='' OR coalesce(p_sha256,'') !~ '^[0-9a-f]{64}$'
       OR p_size IS NULL OR p_size <= 0 OR p_run IS NULL THEN
        RETURN false;
    END IF;
    -- Only objects that actually carry a live attachment row and no direct
    -- ledger may take the legacy receipt path (winner proof supersedes).
    IF NOT EXISTS (
        SELECT 1 FROM public.attachment a
        WHERE a.path = p_object_key AND a.lifecycle_state='live' AND a.status>=0
          AND a.file_hash256 = p_sha256 AND a.size = p_size
    ) OR EXISTS (
        SELECT 1 FROM public.attach_pending p
        WHERE p.object_key = p_object_key AND p.direct_state IS NOT NULL
    ) OR EXISTS (
        SELECT 1 FROM public.attach_direct_attempt w
        WHERE w.object_key = p_object_key
    ) THEN
        RETURN false;
    END IF;
    INSERT INTO public.attachment_talk_part_proof(object_key, sha256, size, worker_run)
    VALUES(p_object_key, p_sha256, p_size, p_run)
    ON CONFLICT (object_key) DO UPDATE SET
        sha256=EXCLUDED.sha256, size=EXCLUDED.size,
        worker_run=EXCLUDED.worker_run, verified_at=clock_timestamp();
    RETURN true;
END $$;
ALTER FUNCTION public.fn_talk_part_proof_record(text,text,bigint,uuid)
    OWNER TO imboy_talk_proof_worker;
REVOKE ALL ON FUNCTION public.fn_talk_part_proof_record(text,text,bigint,uuid)
    FROM PUBLIC, v5_app_runtime, v5_worker, v5_proof;
GRANT EXECUTE ON FUNCTION public.fn_talk_part_proof_record(text,text,bigint,uuid)
    TO imboy_talk_proof_worker;

-- Bounded candidate projection: legacy parts (no direct ledger) whose receipt
-- is missing or stale relative to the current attachment digest.
CREATE FUNCTION public.fn_talk_part_proof_candidates(p_limit integer)
RETURNS TABLE(object_key text, sha256 text, size bigint,
              storage_namespace text, storage_container text, storage_physical_key text)
LANGUAGE sql SECURITY DEFINER SET search_path = pg_catalog, public AS $$
    SELECT a.path, a.file_hash256, a.size,
           a.storage_namespace, a.storage_container, a.storage_physical_key
    FROM public.attachment a
    WHERE a.lifecycle_state='live' AND a.status>=0 AND a.size>0
      AND a.storage_driver='garage' AND a.storage_physical_key IS NOT NULL
      AND NOT EXISTS (SELECT 1 FROM public.attach_pending p
                      WHERE p.object_key=a.path AND p.direct_state IS NOT NULL)
      AND NOT EXISTS (SELECT 1 FROM public.attach_direct_attempt w
                      WHERE w.object_key=a.path)
      AND NOT EXISTS (
          SELECT 1 FROM public.attachment_talk_part_proof r
          WHERE r.object_key=a.path AND r.sha256=a.file_hash256 AND r.size=a.size
      )
    LIMIT greatest(0,least(coalesce(p_limit,0),200))
$$;
ALTER FUNCTION public.fn_talk_part_proof_candidates(integer) OWNER TO imboy_talk_proof_worker;
REVOKE ALL ON FUNCTION public.fn_talk_part_proof_candidates(integer)
    FROM PUBLIC, v5_app_runtime, v5_worker, v5_proof;
GRANT EXECUTE ON FUNCTION public.fn_talk_part_proof_candidates(integer)
    TO imboy_talk_proof_worker;
