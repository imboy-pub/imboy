-- Fixed-vector known-answer check for the member receipt / witness verifier.
-- The constants are the Erlang imboy_journal_decision_v66 attestation of one
-- terminal publication (see test/msg_journal_witness_vector_tests.erl) and the
-- two member signatures over those exact bytes. They are duplicated here on
-- purpose: the Erlang test proves the v66 statement layout and the Ed25519
-- signatures, this script proves that fn_witness_quorum rebuilds the same
-- imboy-terminal-v1 message and that the C verifier accepts only valid votes.
-- Run as a superuser after install.sql with migrations 411 and 413 applied.
\set ON_ERROR_STOP on
BEGIN;
DO $$
DECLARE
    authority bytea := decode('ec172b93ad5e563bf4932c70e1245034c35467ef2efd4d64ebf819683467e2bf','hex');
    a bytea := decode('d75a980182b10ab7d54bfed3c964073a0ee172f3daa62325af021a68f707511a','hex');
    b bytea := decode('3d4017c3e843895a92b70aa74d1b7ebc9c982ccf2ec4968cc0cd55f12af4660c','hex');
    c bytea := decode('fc51cd8e6218a1a38da47ed00230f0580816ed13ba3303ac5deb911548908025','hex');
    h bytea := decode('69b72fe8e1042a6d00ae89defbff590a69e5dc5347bc4f2cc8b666912dd96ec2','hex');
    msg bytea := decode('696d626f792d7465726d696e616c2d7631ec172b93ad5e563bf4932c70e1245034c35467ef2efd4d64ebf819683467e2bf706733302d766563746f7200706172742d3100696e73742d3100000000000000000768616e646f66662d31006465636973696f6e2d31000000018bcfe5680069b72fe8e1042a6d00ae89defbff590a69e5dc5347bc4f2cc8b666912dd96ec2000000000000000100000000000000010000000000000000','hex');
    x bytea := decode('2463ef8f01d59015900b801d980b923d678f6f7b3d868d0f7f2b6a5eb70aa91593085c97eb27cebdd3b1d339a772a2ab18e323c82a304b7744b0d4bbbdb7e00c','hex');
    y bytea := decode('09f07a2f6101bd14441d926792cce7964b81bd996efeec122c50e01a1bb30d67eb9834312cb96612d1f5a59c4521e0a77ff9d7f8b514c138af3cbebbf1246b00','hex');
    r public.msg_journal_witness_root;
    tampered bytea;
BEGIN
    IF (SELECT count(*) FROM pg_proc p JOIN pg_language l ON l.oid=p.prolang
        JOIN pg_roles z ON z.oid=p.proowner
        WHERE z.rolsuper AND l.lanname='c'
          AND p.oid=to_regprocedure('public.imboy_verify_ed25519(bytea,bytea,bytea)')) <> 1 THEN
        RAISE EXCEPTION 'witness_vector_verifier_unavailable';
    END IF;
    IF NOT has_function_privilege('v5_fn_owner',
        'public.imboy_verify_ed25519(bytea,bytea,bytea)','EXECUTE') THEN
        RAISE EXCEPTION 'witness_vector_grant_missing';
    END IF;
    IF NOT public.imboy_verify_ed25519(a,msg,x) THEN
        RAISE EXCEPTION 'witness_vector_erlang_message_mismatch';
    END IF;
    IF NOT public.imboy_verify_ed25519(b,msg,y) THEN
        RAISE EXCEPTION 'witness_vector_second_vote_mismatch';
    END IF;
    tampered := set_byte(x,0,get_byte(x,0) # 1);
    IF public.imboy_verify_ed25519(a,msg,tampered) THEN
        RAISE EXCEPTION 'witness_vector_tampered_signature_accepted';
    END IF;
    IF public.imboy_verify_ed25519(a,msg || decode('00','hex'),x) THEN
        RAISE EXCEPTION 'witness_vector_wrong_message_accepted';
    END IF;
    INSERT INTO public.msg_journal_projector_scope(consumer_id,partition_key,deployment,tenant,lineage)
        VALUES ('pg30-vector','part-1','pg30-vector','pg30-vector','pg30-vector');
    INSERT INTO public.msg_journal_witness_root(consumer_id,partition_key,authority,a,b,c)
        VALUES ('pg30-vector','part-1',authority,a,b,c);
    SELECT * INTO STRICT r FROM public.msg_journal_witness_root
        WHERE consumer_id='pg30-vector' AND partition_key='part-1';
    IF NOT public.fn_witness_ready('pg30-vector','part-1',authority,a,b,c) THEN
        RAISE EXCEPTION 'witness_vector_ready_false';
    END IF;
    -- fn_witness_quorum rebuilds the imboy-terminal-v1 message from these inputs.
    PERFORM public.fn_witness_quorum(r,'inst-1',7,'handoff-1','decision-1',
        1700000000000,h,1,1,0,x,y);
    BEGIN
        PERFORM public.fn_witness_quorum(r,'inst-1',7,'handoff-1','decision-1',
            1700000000000,h,1,1,0,x,x);
        RAISE EXCEPTION 'witness_vector_single_vote_accepted';
    EXCEPTION WHEN raise_exception THEN
        IF SQLERRM <> 'witness_no_quorum' THEN RAISE; END IF;
    END;
    BEGIN
        PERFORM public.fn_witness_quorum(r,'inst-1',8,'handoff-1','decision-1',
            1700000000000,h,1,1,0,x,y);
        RAISE EXCEPTION 'witness_vector_wrong_epoch_accepted';
    EXCEPTION WHEN raise_exception THEN
        IF SQLERRM <> 'witness_no_quorum' THEN RAISE; END IF;
    END;
END $$;
SELECT 'witness_vector=OK';
ROLLBACK;
