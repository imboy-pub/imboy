-- Down: drop the legacy part proof receipt objects and the worker role.
DROP FUNCTION IF EXISTS public.fn_talk_part_proof_candidates(integer);
DROP FUNCTION IF EXISTS public.fn_talk_part_proof_record(text,text,bigint,uuid);
DROP TABLE IF EXISTS public.attachment_talk_part_proof;
DROP ROLE IF EXISTS imboy_talk_proof_worker;
