-- Disposable isolated PG only. Run after migrations 314 and 398 as a test
-- administrator. Use a fresh container/database; discard it after this test.
-- These fixture transitions model a coordinator, not Journal proof.
\set ON_ERROR_STOP on
SET statement_timeout='10s';
SET lock_timeout='2s';
SET ROLE v5_app_runtime;
INSERT INTO public.msg_journal_projector_checkpoint(consumer_id,partition_key,last_partition_seq)
VALUES ('c','p',0), ('c','other',0);
UPDATE public.msg_journal_projector_checkpoint SET last_partition_seq=1 WHERE partition_key='other';
RESET ROLE;
SET ROLE v5_fn_owner;
INSERT INTO public.msg_journal_projector_scope(consumer_id,partition_key,deployment,tenant,lineage)
SELECT 'c', k, 'lab', 't', 'line1' FROM unnest(ARRAY['p','round','expiry','pending','other']) k;
RESET ROLE;
SET ROLE imboy_journal_decision_coordinator;
SELECT public.fn_msg_journal_owner_transition('c','p','reserve','blue',0,'a',0,repeat('A',32));
SELECT public.fn_msg_journal_owner_transition('c','p','reserve','blue',0,'a',0,repeat('A',32));
RESET ROLE;

CREATE FUNCTION pg_temp.deny(stmt text, expected text) RETURNS void LANGUAGE plpgsql AS $$
BEGIN
    BEGIN
        EXECUTE stmt;
    EXCEPTION WHEN SQLSTATE '55000' OR insufficient_privilege THEN
        IF SQLSTATE=expected THEN RETURN; END IF;
        RAISE;
    END;
    RAISE EXCEPTION 'Expected refusal missing';
END
$$;
SET ROLE imboy_journal_decision_coordinator;
SELECT deployment FROM public.msg_journal_projector_scope WHERE consumer_id='c' AND partition_key='p';
SELECT pg_temp.deny($s$SELECT * FROM public.msg_journal_projector_owner$s$,'42501');
SELECT pg_temp.deny($s$SELECT * FROM public.msg_journal_projector_decision$s$,'42501');
SELECT pg_temp.deny($s$UPDATE public.msg_journal_projector_scope SET lineage='other'$s$,'42501');
SELECT pg_temp.deny($s$UPDATE public.msg_journal_projector_checkpoint SET last_partition_seq=99$s$,'42501');
SELECT pg_temp.deny($s$SELECT public.fn_msg_journal_owner_admit('c','p','blue',1,'a',0,1,repeat('A',32),'p-1','lab','t','line1')$s$,'42501');
RESET ROLE;
SET ROLE imboy_journal_decision_reader;
SELECT pg_temp.deny($s$SELECT public.fn_msg_journal_owner_transition('c','p','activate','blue',1,'a',60000,repeat('A',32))$s$,'42501');
SELECT pg_temp.deny($s$SELECT capability_hash FROM public.msg_journal_projector_owner$s$,'42501');
RESET ROLE;
SET ROLE v5_app_runtime;
SELECT pg_temp.deny($s$SELECT public.fn_msg_journal_owner_transition('c','p','activate','blue',1,'a',60000,repeat('A',32))$s$,'42501');
SELECT pg_temp.deny($s$SELECT * FROM public.msg_journal_projector_owner$s$,'42501');
SELECT pg_temp.deny($s$SELECT * FROM public.msg_journal_projector_decision$s$,'42501');
SELECT pg_temp.deny($s$UPDATE public.msg_journal_projector_scope SET lineage='x'$s$,'42501');
SELECT pg_temp.deny($s$SELECT public.fn_msg_journal_owner_admit('c','p','blue',1,'a',0,1,repeat('A',32),'p-1','lab','t','line1')$s$,'55000');
RESET ROLE;
SET ROLE v5_fn_owner;
SELECT pg_temp.deny($s$SELECT public.fn_msg_journal_owner_transition('c','rtc:1','reserve','blue',0,'a',0,repeat('D',32))$s$,'55000');
SELECT pg_temp.deny($s$SELECT public.fn_msg_journal_owner_transition('c',repeat('x',257),'reserve','blue',0,'a',0,repeat('E',32))$s$,'55000');
SELECT pg_temp.deny($s$SELECT public.fn_msg_journal_owner_transition('c','act:1:2','reserve','blue',0,'a',0,repeat('C',32))$s$,'55000');
SELECT public.fn_msg_journal_owner_transition('c','p','activate','blue',1,'a',60000,repeat('A',32));
SELECT public.fn_msg_journal_owner_transition('c','p','renew','blue',1,'a',90000,repeat('A',32));
SELECT public.fn_msg_journal_owner_transition('c','p','renew','blue',1,'a',120000,repeat('A',32));
SELECT pg_temp.deny($s$SELECT public.fn_msg_journal_owner_transition('c','p','renew','blue',1,'a',1,repeat('A',32))$s$,'55000');
SELECT pg_temp.deny($s$SELECT public.fn_msg_journal_owner_transition('c','other','reserve','blue',0,'a',0,repeat('Q',32))$s$,'55000');
SELECT pg_temp.deny($s$SELECT public.fn_msg_journal_owner_transition('c','unscoped','reserve','blue',0,'a',0,repeat('R',32))$s$,'55000');
SELECT pg_temp.deny($s$SELECT public.fn_msg_journal_owner_transition('c','p','renew','green',1,'a',60000,repeat('A',32))$s$,'55000');
RESET ROLE;

SET ROLE v5_app_runtime;
SELECT pg_temp.deny($s$UPDATE public.msg_journal_projector_owner SET epoch=9$s$,'42501');
SELECT pg_temp.deny($s$UPDATE public.msg_journal_projector_decision SET event_id='forged'$s$,'42501');
SELECT pg_temp.deny($s$DELETE FROM public.msg_journal_projector_checkpoint WHERE partition_key='p'$s$,'42501');
SELECT pg_temp.deny($s$UPDATE public.msg_journal_projector_checkpoint SET consumer_id='other' WHERE partition_key='p'$s$,'55000');
SELECT pg_temp.deny($s$SELECT public.fn_msg_journal_owner_admit('c','p','blue',1,'a',0,1,repeat('A',32),'p-1','wrong','t','line1')$s$,'55000');
SELECT pg_temp.deny($s$SELECT public.fn_msg_journal_owner_admit('c','p','blue',1,'a',0,1,repeat('A',32),'p-1','lab','wrong','line1')$s$,'55000');
SELECT pg_temp.deny($s$SELECT public.fn_msg_journal_owner_admit('c','p','blue',1,'a',0,1,repeat('A',32),'p-1','lab','t','wrong')$s$,'55000');
SELECT pg_temp.deny($s$SELECT public.fn_msg_journal_owner_admit('c','p','blue',1,'a',0,1,repeat('A',32),'p-1','lab','t',NULL)$s$,'55000');
SELECT pg_temp.deny($s$SELECT public.fn_msg_journal_owner_admit('c','p','blue',1,'a',0,1,repeat('A',32),repeat('z',1025),'lab','t','line1')$s$,'55000');
BEGIN;
SELECT public.fn_msg_journal_owner_admit('c','p','blue',1,'a',0,1,repeat('A',32),'p-1','lab','t','line1');
UPDATE public.msg_journal_projector_checkpoint SET last_partition_seq=1 WHERE partition_key='p';
COMMIT;
SELECT pg_temp.deny($s$UPDATE public.msg_journal_projector_checkpoint SET partition_key='x' WHERE partition_key='p'$s$,'55000');
SELECT pg_temp.deny($s$UPDATE public.msg_journal_projector_checkpoint SET last_partition_seq=1 WHERE partition_key='p'$s$,'55000');
SELECT pg_temp.deny($s$SELECT public.fn_msg_journal_owner_admit('c','p','blue',1,'a',1,2,repeat('A',32),NULL,'lab','t','line1')$s$,'55000');
SELECT pg_temp.deny($s$SELECT public.fn_msg_journal_owner_admit('c','p','blue',1,'a',1,2,repeat('B',32),'p-2','lab','t','line1')$s$,'55000');
SELECT pg_temp.deny($s$SELECT public.fn_msg_journal_owner_admit('c','p','blue',1,'a',1,3,repeat('A',32),'p-3','lab','t','line1')$s$,'55000');
BEGIN;
SET CONSTRAINTS ALL IMMEDIATE;
SELECT pg_temp.deny($s$SELECT public.fn_msg_journal_owner_admit('c','p','blue',1,'a',1,2,repeat('A',32),'p-2','lab','t','line1')$s$,'55000');
ROLLBACK;
BEGIN;
SELECT public.fn_msg_journal_owner_admit('c','p','blue',1,'a',1,2,repeat('A',32),'p-2','lab','t','line1');
UPDATE public.msg_journal_projector_checkpoint SET last_partition_seq=2 WHERE partition_key='p';
COMMIT;
RESET ROLE;

SET ROLE v5_fn_owner;
SELECT public.fn_msg_journal_owner_transition('c','p','freeze','blue',1,'a',0,repeat('A',32));
SELECT pg_temp.deny($s$SELECT public.fn_msg_journal_owner_transition('c','p','renew','blue',1,'a',60000,repeat('A',32))$s$,'55000');
SELECT public.fn_msg_journal_owner_transition('c','p','reserve','green',1,'b',0,repeat('B',32));
SELECT public.fn_msg_journal_owner_transition('c','p','activate','green',2,'b',60000,repeat('B',32));
RESET ROLE;
SET ROLE v5_app_runtime;
BEGIN;
SELECT public.fn_msg_journal_owner_admit('c','p','green',2,'b',2,3,repeat('B',32),'p-3','lab','t','line1');
UPDATE public.msg_journal_projector_checkpoint SET last_partition_seq=3 WHERE partition_key='p';
COMMIT;
SELECT pg_temp.deny($s$SELECT public.fn_msg_journal_owner_admit('c','p','blue',1,'a',3,4,repeat('A',32),'p-4','lab','t','line1')$s$,'55000');
SELECT pg_temp.deny($s$UPDATE public.msg_journal_projector_checkpoint SET last_partition_seq=4 WHERE partition_key='p'$s$,'55000');
RESET ROLE;

DO $$
BEGIN
    IF NOT EXISTS (SELECT FROM public.msg_journal_projector_checkpoint
        WHERE consumer_id='c' AND partition_key='p' AND last_partition_seq=3)
        OR NOT EXISTS (SELECT FROM public.msg_journal_projector_owner
        WHERE consumer_id='c' AND partition_key='p' AND epoch=2 AND instance_id='green') THEN
        RAISE EXCEPTION 'wrong final owner or prefix';
    END IF;
END
$$;


-- Two blue -> green -> blue cycles on a separate key. These are PG-only
-- transitions driven by a fixture, without distributed handoff evidence.
-- Each generated statement uses its own transaction. Replay every older
-- generation at a valid next position before committing the current one.
CREATE PROCEDURE pg_temp.move_owner(g integer) LANGUAGE plpgsql AS $$
DECLARE
    i integer;
    ident text;
BEGIN
    FOR i IN greatest(1,g-1)..g LOOP
        ident := CASE WHEN i%2=1 THEN 'blue' ELSE 'green' END || i;
        IF i<g THEN
            PERFORM public.fn_msg_journal_owner_transition('c','round','freeze',
                ident,i,ident,0,repeat(ident,8));
        ELSE
            IF public.fn_msg_journal_owner_transition('c','round','reserve',
                ident,i-1,ident,0,repeat(ident,8)) <> i THEN
                RAISE EXCEPTION 'wrong generation';
            END IF;
            PERFORM public.fn_msg_journal_owner_transition('c','round','activate',
                ident,i,ident,60000,repeat(ident,8));
        END IF;
    END LOOP;
END
$$;
CREATE PROCEDURE pg_temp.write_owner(g integer) LANGUAGE plpgsql AS $$
DECLARE
    i integer;
    ident text;
BEGIN
    FOR i IN 1..g LOOP
        ident := CASE WHEN i%2=1 THEN 'blue' ELSE 'green' END || i;
        IF i<g THEN
            PERFORM pg_temp.deny(format(
                'SELECT public.fn_msg_journal_owner_admit(''c'',''round'',%L,%s,%L,%s,%s,%L,%L,''lab'',''t'',''line1'')',
                ident,i,ident,g-1,g,repeat(ident,8),'round-'||g), '55000');
        ELSE
            PERFORM public.fn_msg_journal_owner_admit('c','round',ident,i,ident,g-1,g,repeat(ident,8),'round-'||g,'lab','t','line1');
            UPDATE public.msg_journal_projector_checkpoint SET last_partition_seq=g
                WHERE consumer_id='c' AND partition_key='round';
            IF NOT FOUND THEN RAISE EXCEPTION 'checkpoint missing'; END IF;
        END IF;
    END LOOP;
END
$$;
SELECT 'SET ROLE v5_fn_owner', format('CALL pg_temp.move_owner(%s)',g),
       'RESET ROLE', 'SET ROLE v5_app_runtime', format('CALL pg_temp.write_owner(%s)',g),
       'RESET ROLE' FROM generate_series(1,5) g ORDER BY g
\gexec
SET ROLE v5_app_runtime;
SELECT pg_temp.deny($s$SELECT public.fn_msg_journal_owner_admit('c','p','blue5',5,'blue5',3,4,repeat('blue5',8),'p-4','lab','t','line1')$s$,'55000');
RESET ROLE;
DO $$
BEGIN
    IF NOT EXISTS (SELECT FROM public.msg_journal_projector_checkpoint
        WHERE consumer_id='c' AND partition_key='round' AND last_partition_seq=5) THEN
        RAISE EXCEPTION 'round trip position mismatch';
    END IF;
END
$$;
SELECT 'owner_pg_fence isolated SQL and round trips PASS';

SET ROLE v5_app_runtime;
DO $$
BEGIN
    IF NOT EXISTS (SELECT FROM public.fn_msg_journal_owner_status('c','round')
        WHERE phase='ACTIVE' AND committed_p=5 AND generation=5 AND lease_valid)
        OR NOT EXISTS (SELECT FROM public.fn_msg_journal_owner_status('c','unknown')
        WHERE phase='UNREGISTERED' AND committed_p=0 AND generation=0 AND NOT lease_valid)
    THEN RAISE EXCEPTION 'owner readback mismatch'; END IF;
END
$$;
BEGIN;
SELECT public.fn_msg_journal_owner_admit('c','round','blue5',5,'blue5',5,6,repeat('blue5',8),'round-6','lab','t','line1');
UPDATE public.msg_journal_projector_checkpoint SET last_partition_seq=6
    WHERE consumer_id='c' AND partition_key='round';
DO $$
BEGIN
    IF EXISTS (SELECT FROM public.fn_msg_journal_owner_status('c','round'))
    THEN RAISE EXCEPTION 'uncommitted observation escaped'; END IF;
END
$$;
ROLLBACK;
RESET ROLE;
DO $$
BEGIN
    IF (SELECT count(*) FROM public.msg_journal_projector_decision) <> 8
        OR NOT EXISTS (SELECT FROM public.msg_journal_projector_decision
            WHERE protocol=2 AND deployment='lab' AND tenant='t' AND lineage='line1'
              AND consumer_id='c' AND partition_key='p' AND instance_id='green'
              AND epoch=2 AND handoff_id='b' AND from_seq=2 AND through_seq=3
              AND event_id='p-3')
        OR EXISTS (SELECT FROM public.msg_journal_projector_decision
            WHERE partition_key='round' AND through_seq=6)
    THEN RAISE EXCEPTION 'decision commit or rollback mismatch'; END IF;
END
$$;
SELECT pg_temp.deny($s$UPDATE public.msg_journal_projector_decision SET event_id='other'$s$,'55000');
SELECT pg_temp.deny($s$DELETE FROM public.msg_journal_projector_decision$s$,'55000');
SELECT 'owner readback and immutable decisions PASS';

-- Expiry does not mutate ACTIVE into FROZEN, so consumers must not use
-- the phase alone. No old activation or renewal may resurrect this lease.
SET ROLE v5_fn_owner;
SELECT public.fn_msg_journal_owner_transition('c','expiry','reserve','blue',0,'expiry',0,repeat('F',32));
SELECT public.fn_msg_journal_owner_transition('c','expiry','activate','blue',1,'expiry',80,repeat('F',32));
SELECT pg_sleep(0.12);
SELECT pg_temp.deny($s$SELECT public.fn_msg_journal_owner_transition('c','expiry','renew','blue',1,'expiry',60000,repeat('F',32))$s$,'55000');
SELECT pg_temp.deny($s$SELECT public.fn_msg_journal_owner_transition('c','expiry','activate','blue',1,'expiry',60000,repeat('F',32))$s$,'55000');
RESET ROLE;
SET ROLE v5_app_runtime;
SELECT pg_temp.deny($s$SELECT public.fn_msg_journal_owner_admit('c','expiry','blue',1,'expiry',0,1,repeat('F',32),'expiry-1','lab','t','line1')$s$,'55000');
DO $$
BEGIN
    IF NOT EXISTS (SELECT FROM public.fn_msg_journal_owner_status('c','expiry')
        WHERE phase='ACTIVE' AND generation=1 AND NOT lease_valid AND committed_p=0)
    THEN RAISE EXCEPTION 'expired owner resurrected'; END IF;
END
$$;
RESET ROLE;
SELECT 'expired generation remains denied PASS';

-- An early flush followed by a late commit cannot revive the old lease.
SET ROLE v5_fn_owner;
SELECT public.fn_msg_journal_owner_transition('c','pending','reserve','blue',0,'pending',0,repeat('Y',32));
SELECT public.fn_msg_journal_owner_transition('c','pending','activate','blue',1,'pending',300,repeat('Y',32));
BEGIN;
SELECT public.fn_msg_journal_owner_transition('c','pending','renew','blue',1,'pending',60000,repeat('Y',32));
SET CONSTRAINTS trg_msg_journal_owner_commit IMMEDIATE;
SELECT pg_sleep(0.4);
COMMIT;
SELECT pg_temp.deny($s$SELECT public.fn_msg_journal_owner_transition('c','pending','renew','blue',1,'pending',90000,repeat('Y',32))$s$,'55000');
SELECT pg_temp.deny($s$SELECT public.fn_msg_journal_owner_admit('c','pending','blue',1,'pending',0,1,repeat('Y',32),'late','lab','t','line1')$s$,'55000');
SELECT public.fn_msg_journal_owner_transition('c','pending','freeze','blue',1,'pending',0,repeat('Y',32));
SELECT public.fn_msg_journal_owner_transition('c','pending','reserve','blue',1,'next',0,repeat('U',32));
SELECT public.fn_msg_journal_owner_transition('c','pending','activate','blue',2,'next',60000,repeat('U',32));
RESET ROLE;
SET ROLE v5_app_runtime;
SELECT pg_temp.deny($s$SELECT public.fn_msg_journal_owner_admit('c','pending','blue',1,'pending',0,1,repeat('Y',32),'pending-1','lab','t','line1')$s$,'55000');
BEGIN;
SELECT public.fn_msg_journal_owner_admit('c','pending','blue',2,'next',0,1,repeat('U',32),'pending-1','lab','t','line1');
UPDATE public.msg_journal_projector_checkpoint SET last_partition_seq=1 WHERE partition_key='pending';
COMMIT;
RESET ROLE;
SELECT 'same epoch renewal and late commit exclusion PASS';
