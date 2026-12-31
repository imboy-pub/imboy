BEGIN;
SET LOCAL statement_timeout='5s';
INSERT INTO public.attachment(id,path,creator_user_id,scope,scope_ref,status)
VALUES(76601,'qa766/key',7661,'c2c','c2c:7661:7662',1),
      (76602,'qa766/free',7661,'c2c','c2c:7661:7662',1);
INSERT INTO public.msg_store(id,chat_type,conv_key,conv_seq,msg_id,msg_type,from_id,to_id,payload)
VALUES(76601,'c2c','c2c:7661:7662',1,'qa766a','image',7661,7662,'{"uri":"qa766/key"}');
INSERT INTO public.msg_s2c_delete_tombstone VALUES('c2c:7661:7662','qa766a',1,0,'qa766evt1');
INSERT INTO public.attachment(id,path,creator_user_id,scope,scope_ref,status)
SELECT 76600+i,'qa766/'||i,7651,'c2c','c2c:7651:7662',1 FROM generate_series(3,6) i;
INSERT INTO public.msg_c2c(id,from_id,to_id,msg_id,msg_type,payload,conv_seq)
VALUES (76607,7651,7662,'qa766hist','image','{"uri":"qa766/3"}',7);
INSERT INTO public.msg_store_staging(id,type,msg_id,msg_type,payload,from_id,to_id,conv_seq)
VALUES (76608,'c2c','qa766pending','file',to_jsonb('{"object_key":"qa766/4"}'::text),7651,7662,8);
