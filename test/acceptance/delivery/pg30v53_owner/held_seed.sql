INSERT INTO public."user"(id,password,account,account_type,status,reg_ip,reg_cosv)
  VALUES (90001,'x','ownfixture1',0,1,'127.0.0.1','x'), (90002,'x','ownfixture2',0,1,'127.0.0.1','x');
INSERT INTO public.organization(id,name,owner_id,status,branding,settings,created_at,updated_at)
  VALUES (90003,'owner-fixture',90001,'active','{}','{}',now(),now());
INSERT INTO public.enterprise_application(id,organization_id,principal_user_id,application_key,name)
  VALUES (90004,90003,90002,'owner-fixture','owner fixture');
INSERT INTO public.bot(user_id,name,username,owner_uid,webhook_url,events,is_public,status,created_at,updated_at)
  VALUES (90002,'fixture','eapp_owner_fixture',90002,'http://127.0.0.1:1/fixture',
          '["message.enterprise.read"]',false,1,now(),now());
