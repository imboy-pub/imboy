-- Rollback for 00000313_msg_journal_c2c_cutover.up.sql.
-- Safe only before any production Journal cutover records are created.
DROP TRIGGER IF EXISTS trg_msg_journal_c2c_cutover_immutable ON public.msg_journal_c2c_cutover;
DROP FUNCTION IF EXISTS public.fn_msg_journal_c2c_cutover_immutable();
DROP TABLE IF EXISTS public.msg_journal_c2c_cutover;