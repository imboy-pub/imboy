\set ON_ERROR_STOP on
BEGIN;
CREATE FUNCTION public.imboy_verify_ed25519(bytea,bytea,bytea) RETURNS boolean
AS '$libdir/imboy_verify_ed25519','imboy_verify_ed25519'
LANGUAGE C IMMUTABLE STRICT PARALLEL SAFE;
REVOKE ALL ON FUNCTION public.imboy_verify_ed25519(bytea,bytea,bytea) FROM PUBLIC;
GRANT EXECUTE ON FUNCTION public.imboy_verify_ed25519(bytea,bytea,bytea) TO v5_fn_owner;
COMMIT;
