CREATE FUNCTION pg_temp.expect(stage text, asset bigint, expected boolean) RETURNS text
LANGUAGE plpgsql AS $$
DECLARE actual boolean;
BEGIN
 EXECUTE 'EXECUTE check_ref('||asset||',7662)' INTO actual;
 IF actual IS DISTINCT FROM expected THEN RAISE EXCEPTION '% expected % got %',stage,expected,actual; END IF;
 RETURN stage||' OK';
END $$;
SELECT pg_temp.expect('history_deleted',76601,false);
SELECT pg_temp.expect('unbound',76602,true);
INSERT INTO public.msg_store(id,chat_type,conv_key,conv_seq,msg_id,msg_type,from_id,to_id,payload)
VALUES(76602,'c2c','c2c:7661:7662',2,'qa766b','file',7661,7662,'{"object_key":"qa766/key"}');
SELECT pg_temp.expect('shared_live',76601,true);
INSERT INTO public.msg_s2c_delete_tombstone VALUES('c2c:7661:7662','qa766b',2,7661,'qa766evt2');
SELECT pg_temp.expect('self_only',76601,true);
INSERT INTO public.msg_s2c_delete_tombstone VALUES('c2c:7661:7662','qa766b',2,0,'qa766evt3');
SELECT pg_temp.expect('all_deleted',76601,false);
INSERT INTO public.msg_store(id,chat_type,conv_key,conv_seq,msg_id,msg_type,from_id,to_id,payload)
VALUES(76603,'c2c','c2c:7661:7662',3,'qa766c','image',7661,7662,'{"uri":"qa766/key","object_key":"different"}'),
      (76604,'c2c','c2c:7661:7662',4,'qa766d','image',7661,7662,'invalid'),
      (76605,'c2c','c2c:7661:7662',5,'qa766e','text',7661,7662,'{"uri":"qa766/key"}');
SELECT pg_temp.expect('no_spurious_grants',76601,false);
INSERT INTO public.msg_c2c(id,from_id,to_id,msg_id,msg_type,payload,conv_seq)
VALUES (76609,7651,7662,'qa766formal','image','{"uri":"qa766/5"}',9);
INSERT INTO public.msg_store_staging(id,type,msg_id,msg_type,payload,from_id,to_id,conv_seq)
VALUES (76610,'c2c','qa766new','image','{"uri":"qa766/6"}',7651,7662,10);
DELETE FROM public.msg_c2c WHERE id IN (76607,76609) AND msg_id IN ('qa766hist','qa766formal');
DELETE FROM public.msg_store_staging WHERE id IN (76608,76610) AND msg_id IN ('qa766pending','qa766new');
INSERT INTO public.msg_s2c_delete_tombstone VALUES
('c2c:7651:7662','qa766hist',7,0,'qa766evt7'),
('c2c:7651:7662','qa766pending',8,0,'qa766evt8'),
('c2c:7651:7662','qa766formal',9,0,'qa766evt9'),
('c2c:7651:7662','qa766new',10,0,'qa766evt10');
SELECT pg_temp.expect('formal_no_archive',76605,false);
SELECT pg_temp.expect('formal_history',76603,false);
SELECT pg_temp.expect('staging_history_wrapped',76604,false);
SELECT pg_temp.expect('staging_no_archive',76606,false);
DEALLOCATE check_ref;
INSERT INTO public.msg_c2c(id,from_id,to_id,msg_id,msg_type,payload,conv_seq)
VALUES (76606,7662,7663,'qa766forward','file','{"uri":"qa766/key"}',1);
INSERT INTO public.c2c_forward_source_fact(msg_id,sender_id,recipient_id,conv_seq)
VALUES('qa766forward',7662,7663,1);
INSERT INTO public.forward_attachment_reference(object_key,source_type,source_msg_id,target_type,target_msg_id,target_sender,target_id,target_seq)
VALUES('qa766/key','c2c','qa766a','c2c','qa766forward',7662,7663,1);
DO $$ BEGIN
 IF NOT public.fn_forward_attachment_authorize('qa766/key',7662,false)
    OR NOT public.fn_forward_attachment_authorize('qa766/key',7663,false)
    OR public.fn_forward_attachment_authorize('qa766/key',7664,false)
 THEN RAISE EXCEPTION 'independent forward'; END IF;
END $$;
SELECT 'forward_preserved OK';
DELETE FROM public.msg_c2c WHERE id=76606 AND msg_id='qa766forward' AND from_id=7662 AND to_id=7663 AND conv_seq=1;
DO $$ BEGIN
 IF public.fn_forward_attachment_authorize('qa766/key',7662,false)
    OR public.fn_forward_attachment_authorize('qa766/key',7663,false)
 THEN RAISE EXCEPTION 'removed forward'; END IF;
END $$;
SELECT 'removed_forward OK';
