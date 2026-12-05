-- Revoke application access; retain the immutable cutover records.
REVOKE SELECT, INSERT, UPDATE ON public.msg_journal_c2c_cutover FROM v5_app_runtime;
