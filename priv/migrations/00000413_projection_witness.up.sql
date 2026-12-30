-- Provision one authority and three distinct member keys per scoped partition.
-- No runtime role can enroll keys. The verifier must be provisioned by the DBA.
CREATE TABLE public.msg_journal_witness_root (
 consumer_id text, partition_key text, authority bytea NOT NULL CHECK(octet_length(authority)=32),
 a bytea NOT NULL, b bytea NOT NULL, c bytea NOT NULL,
 CHECK(octet_length(a)=32 AND octet_length(b)=32 AND octet_length(c)=32 AND a<>b AND a<>c AND b<>c),
 PRIMARY KEY(consumer_id,partition_key),
 FOREIGN KEY(consumer_id,partition_key) REFERENCES public.msg_journal_projector_scope
);
CREATE TABLE public.msg_journal_projection_witness (
 consumer_id text, partition_key text, authority bytea NOT NULL,
 instance_id text NOT NULL, epoch bigint NOT NULL, handoff_id text NOT NULL,
 decision_id text NOT NULL, deadline_ms bigint NOT NULL CHECK(deadline_ms>0),
 publish_index bigint NOT NULL CHECK(publish_index>0), publish_term bigint NOT NULL CHECK(publish_term>0),
 payload_hash bytea NOT NULL CHECK(octet_length(payload_hash)=32),
 upper_ms bigint NOT NULL CHECK(upper_ms=-1 OR (upper_ms>0 AND upper_ms<deadline_ms)),
 released boolean NOT NULL DEFAULT false,
 PRIMARY KEY(consumer_id,partition_key,publish_index,publish_term),
 FOREIGN KEY(consumer_id,partition_key) REFERENCES public.msg_journal_witness_root
);
ALTER TABLE public.msg_journal_witness_root OWNER TO v5_fn_owner;
ALTER TABLE public.msg_journal_projection_witness OWNER TO v5_fn_owner;
REVOKE ALL ON public.msg_journal_witness_root,public.msg_journal_projection_witness
 FROM PUBLIC,v5_app_runtime,imboy_journal_role_projector,imboy_journal_decision_coordinator,imboy_journal_decision_reader;
GRANT SELECT ON public.msg_journal_projection_witness TO imboy_journal_decision_reader;
ALTER TABLE public.msg_journal_projector_owner ADD COLUMN witness_index bigint;
CREATE FUNCTION public.fn_witness_fence() RETURNS trigger LANGUAGE plpgsql AS $$
BEGIN
 IF OLD.witness_index IS NOT NULL AND (TG_OP='DELETE' OR
    (NEW.witness_index IS NOT NULL AND
     (to_jsonb(NEW)-ARRAY['lease_until','prior_deadline','renewal_xid']) IS DISTINCT FROM
     (to_jsonb(OLD)-ARRAY['lease_until','prior_deadline','renewal_xid']))) THEN
   RAISE EXCEPTION 'publication_unresolved';
 END IF;
 IF TG_OP='DELETE' THEN RETURN OLD; END IF;
 RETURN NEW;
END $$;
REVOKE ALL ON FUNCTION public.fn_witness_fence() FROM PUBLIC;
CREATE TRIGGER trg_witness_fence BEFORE UPDATE OR DELETE ON public.msg_journal_projector_owner
 FOR EACH ROW EXECUTE FUNCTION public.fn_witness_fence();

-- The payload digest covers the full domain, key, actor, operation and cutoff.
-- Require independent member receipts before pinning and again before release.
CREATE FUNCTION public.fn_witness_quorum(r public.msg_journal_witness_root,
 actor text,g bigint,tag text,d text,lim bigint,h bytea,i bigint,t bigint,u bigint,x bytea,y bytea) RETURNS void
 LANGUAGE plpgsql SET search_path=pg_catalog,pg_temp AS $$
DECLARE m bytea; votes int;
BEGIN
 IF NOT EXISTS (SELECT FROM pg_proc p JOIN pg_language l ON p.prolang=l.oid
    JOIN pg_roles z ON z.oid=p.proowner WHERE z.rolsuper AND l.lanname='c'
    AND p.oid=to_regprocedure('public.imboy_verify_ed25519(bytea,bytea,bytea)')) THEN
   RAISE EXCEPTION 'witness_verifier_unavailable';
 END IF;
 m:=convert_to('imboy-terminal-v1','UTF8')||r.authority
   ||textsend(r.consumer_id)||decode('00','hex')||textsend(r.partition_key)||decode('00','hex')
   ||textsend(actor)||decode('00','hex')||int8send(g)||textsend(tag)||decode('00','hex')
   ||textsend(d)||decode('00','hex')||int8send(lim)||h||int8send(i)||int8send(t)||int8send(u);
 SELECT count(*) INTO votes FROM unnest(ARRAY[r.a,r.b,r.c]) k
 WHERE public.imboy_verify_ed25519(k,m,x) OR public.imboy_verify_ed25519(k,m,y);
 IF votes<2 THEN RAISE EXCEPTION 'witness_no_quorum'; END IF;
END $$;
ALTER FUNCTION public.fn_witness_quorum OWNER TO v5_fn_owner;
REVOKE ALL ON FUNCTION public.fn_witness_quorum FROM PUBLIC;

CREATE FUNCTION public.fn_projection_witness(c text,k text,actor text,g bigint,tag text,
 d text,lim bigint,i bigint,t bigint,h bytea,pk bytea,x bytea,y bytea,finish boolean)
 RETURNS bigint LANGUAGE plpgsql SECURITY DEFINER STRICT SET search_path=pg_catalog,pg_temp AS $$
DECLARE o public.msg_journal_projector_owner; r public.msg_journal_witness_root;
 w public.msg_journal_projection_witness; u bigint;
BEGIN
 IF current_setting('server_encoding')<>'UTF8' OR current_setting('synchronous_commit')<>'on' OR pg_is_in_recovery() THEN
   RAISE EXCEPTION 'witness_durability_required';
 END IF;
 SELECT * INTO STRICT o FROM public.msg_journal_projector_owner WHERE consumer_id=c AND partition_key=k FOR UPDATE;
 SELECT * INTO STRICT r FROM public.msg_journal_witness_root WHERE consumer_id=$1 AND partition_key=k AND authority=pk;
 SELECT * INTO w FROM public.msg_journal_projection_witness WHERE consumer_id=c AND partition_key=k
    AND publish_index=i AND publish_term=t;
 IF FOUND THEN
   IF (w.payload_hash,w.authority,w.decision_id,w.deadline_ms,w.epoch,w.instance_id,w.handoff_id)
     IS DISTINCT FROM (h,pk,d,lim,g,actor,tag) THEN RAISE EXCEPTION 'witness_conflict'; END IF;
   IF finish THEN
     PERFORM public.fn_witness_quorum(r,actor,g,tag,d,lim,h,i,t,w.upper_ms,x,y);
     UPDATE public.msg_journal_projector_owner SET witness_index=NULL
       WHERE consumer_id=c AND partition_key=k AND witness_index=i AND epoch=g;
     UPDATE public.msg_journal_projection_witness SET released=true
       WHERE consumer_id=c AND partition_key=k AND publish_index=i AND publish_term=t AND NOT released;
   END IF;
   RETURN w.upper_ms;
 END IF;
 IF finish OR o.witness_index IS NOT NULL THEN RAISE EXCEPTION 'witness_unresolved'; END IF;
 PERFORM public.fn_witness_quorum(r,actor,g,tag,d,lim,h,i,t,0,x,y);
 IF NOT EXISTS (SELECT FROM public.msg_journal_projector_decision q WHERE q.consumer_id=c
   AND q.partition_key=k AND q.decision_id=d::uuid AND q.epoch<=g) THEN
    RAISE EXCEPTION 'witness_missing_decision';
 END IF;
 u:=ceil(extract(epoch FROM clock_timestamp())*1000)::bigint;
 IF (o.instance_id,o.epoch,o.handoff_id,o.phase) IS DISTINCT FROM (actor,g,tag,'ACTIVE'::text)
    OR u>=lim OR lim>floor(extract(epoch FROM o.lease_until)*1000)
    OR NOT public.fn_msg_journal_lease_live(o) THEN u:=-1;
 END IF;
 INSERT INTO public.msg_journal_projection_witness VALUES(c,k,pk,actor,g,tag,d,lim,i,t,h,u,false);
 IF o.epoch=g THEN
   UPDATE public.msg_journal_projector_owner SET witness_index=i WHERE consumer_id=c AND partition_key=k;
 END IF;
 RETURN u;
END $$;
ALTER FUNCTION public.fn_projection_witness OWNER TO v5_fn_owner;
REVOKE ALL ON FUNCTION public.fn_projection_witness FROM PUBLIC,v5_app_runtime,imboy_journal_role_projector,imboy_journal_decision_reader;
GRANT EXECUTE ON FUNCTION public.fn_projection_witness TO imboy_journal_decision_coordinator;

-- Compare approved pins without exposing the enrollment table to the reader.
CREATE FUNCTION public.fn_witness_ready(cons text,part text,pk bytea,k1 bytea,k2 bytea,k3 bytea)
 RETURNS boolean LANGUAGE sql STABLE STRICT SECURITY DEFINER SET search_path=pg_catalog,pg_temp AS $$
 SELECT NOT pg_is_in_recovery() AND EXISTS (
   SELECT FROM public.msg_journal_witness_root r
   WHERE r.consumer_id=cons AND r.partition_key=part AND r.authority=pk
     AND pk NOT IN (k1,k2,k3) AND ARRAY[k1,k2,k3] @> ARRAY[r.a,r.b,r.c])
 AND EXISTS (SELECT FROM pg_proc p JOIN pg_language l ON p.prolang=l.oid
   JOIN pg_roles z ON z.oid=p.proowner WHERE z.rolsuper AND l.lanname='c'
   AND p.oid=to_regprocedure('public.imboy_verify_ed25519(bytea,bytea,bytea)')
   AND has_function_privilege(current_user,p.oid,'EXECUTE'))
$$;
ALTER FUNCTION public.fn_witness_ready OWNER TO v5_fn_owner;
REVOKE ALL ON FUNCTION public.fn_witness_ready FROM PUBLIC,v5_app_runtime,imboy_journal_role_projector,imboy_journal_decision_coordinator;
GRANT EXECUTE ON FUNCTION public.fn_witness_ready TO imboy_journal_decision_reader;
