-- Never remove a live or historical registration and reopen legacy writes.
LOCK TABLE public.msg_journal_projector_checkpoint, public.msg_journal_projector_owner
    IN ACCESS EXCLUSIVE MODE;
DO $$
BEGIN
    IF EXISTS (SELECT 1 FROM public.msg_journal_projector_owner) THEN
        RAISE EXCEPTION 'projector_owner_downgrade_blocked' USING ERRCODE='55000';
    END IF;
END
$$;
DROP TRIGGER trg_msg_journal_owner_guard ON public.msg_journal_projector_checkpoint;
DROP TRIGGER trg_msg_journal_owner_commit ON public.msg_journal_projector_owner;
DROP FUNCTION public.fn_msg_journal_owner_guard();
DROP FUNCTION public.fn_msg_journal_owner_commit();
DROP FUNCTION public.fn_msg_journal_owner_admit(text,text,text,bigint,text,bigint,bigint,text,text,text,text,text);
DROP FUNCTION public.fn_msg_journal_owner_transition(text,text,text,text,bigint,text,integer,text);
DROP FUNCTION public.fn_msg_journal_owner_status(text,text);
REVOKE SELECT ON public.msg_journal_projector_checkpoint FROM imboy_journal_decision_reader;
DROP TABLE public.msg_journal_projector_decision;
DROP FUNCTION public.fn_msg_journal_reader_deadline(text,text);
DROP FUNCTION public.fn_msg_journal_reader_live(text,text);
DROP FUNCTION public.fn_msg_journal_lease_live(public.msg_journal_projector_owner);
DROP TABLE public.msg_journal_projector_owner;
DROP TABLE public.msg_journal_projector_scope;
DROP FUNCTION public.fn_msg_journal_decision_immutable();
