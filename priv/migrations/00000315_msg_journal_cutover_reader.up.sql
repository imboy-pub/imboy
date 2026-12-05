-- Runtime access for the fenced C2C cutover mapping.
-- The table remains owned by the migration/function owner; application code
-- can prepare, activate and read mappings but cannot delete or rewrite origins.
ALTER TABLE public.msg_journal_c2c_cutover OWNER TO v5_fn_owner;
REVOKE ALL ON public.msg_journal_c2c_cutover FROM PUBLIC;
GRANT SELECT, INSERT, UPDATE ON public.msg_journal_c2c_cutover TO v5_app_runtime;
