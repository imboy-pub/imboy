LOCK TABLE public.msg_journal_projector_owner, public.msg_journal_projection_witness,
 public.msg_journal_witness_root IN ACCESS EXCLUSIVE MODE;
DO $$ BEGIN
 IF EXISTS(SELECT FROM public.msg_journal_witness_root) THEN RAISE EXCEPTION 'witness_downgrade_blocked'; END IF;
END $$;
DROP FUNCTION public.fn_witness_ready;
DROP TRIGGER trg_witness_fence ON public.msg_journal_projector_owner;
DROP FUNCTION public.fn_witness_fence();
DROP FUNCTION public.fn_projection_witness;
DROP FUNCTION public.fn_witness_quorum;
ALTER TABLE public.msg_journal_projector_owner DROP COLUMN witness_index;
DROP TABLE public.msg_journal_projection_witness, public.msg_journal_witness_root;
