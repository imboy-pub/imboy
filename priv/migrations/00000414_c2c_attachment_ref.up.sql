-- Persistent identities survive archive retention. Only a global delete removes a grant.
CREATE TABLE public.c2c_attachment_ref (
    attachment_id bigint NOT NULL,
    recipient_id bigint NOT NULL,
    conv_key text NOT NULL,
    msg_id text NOT NULL,
    conv_seq bigint NOT NULL CHECK (conv_seq > 0),
    PRIMARY KEY (attachment_id, recipient_id, conv_key, msg_id, conv_seq)
);
ALTER TABLE public.c2c_attachment_ref OWNER TO v5_fn_owner;
REVOKE ALL ON public.c2c_attachment_ref FROM PUBLIC;
GRANT SELECT ON public.c2c_attachment_ref TO v5_app_runtime;

CREATE FUNCTION public.fn_c2c_attachment_key(body text) RETURNS text
LANGUAGE plpgsql STABLE STRICT SET search_path = pg_catalog, pg_temp AS $$
DECLARE doc jsonb;
BEGIN
    IF NOT pg_input_is_valid(body, 'jsonb') THEN RETURN NULL; END IF;
    doc := body::jsonb;
    IF jsonb_typeof(doc) <> 'object'
       OR (doc ? 'uri' AND jsonb_typeof(doc->'uri') <> 'string')
       OR (doc ? 'object_key' AND jsonb_typeof(doc->'object_key') <> 'string')
       OR (doc ?& ARRAY['uri','object_key'] AND doc->>'uri' <> doc->>'object_key')
    THEN RETURN NULL; END IF;
    RETURN nullif(coalesce(doc->>'uri', doc->>'object_key'), '');
END $$;

CREATE FUNCTION public.fn_c2c_attachment_capture() RETURNS trigger
LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog, pg_temp AS $$
DECLARE
    conversation text := 'c2c:'||least(NEW.from_id,NEW.to_id)||':'||greatest(NEW.from_id,NEW.to_id);
    body text := NEW.payload::text;
BEGIN
    IF TG_ARGV[0]='archive' THEN
        IF NEW.conv_key IS DISTINCT FROM conversation THEN RETURN NEW; END IF;
    ELSIF TG_ARGV[0]='staging' THEN
        IF jsonb_typeof(NEW.payload)='string' THEN body := NEW.payload #>> '{}'; END IF;
    END IF;
    INSERT INTO public.c2c_attachment_ref
    SELECT a.id, NEW.to_id, conversation, NEW.msg_id, NEW.conv_seq
    FROM public.attachment a
    WHERE a.path=public.fn_c2c_attachment_key(body)
      AND a.scope='c2c' AND a.scope_ref=conversation AND a.creator_user_id=NEW.from_id
    ON CONFLICT DO NOTHING;
    RETURN NEW;
END $$;
ALTER FUNCTION public.fn_c2c_attachment_capture() OWNER TO v5_fn_owner;
REVOKE ALL ON FUNCTION public.fn_c2c_attachment_capture() FROM PUBLIC;

-- Archive writes are optional. Capture accepted and delivered identities independently.
CREATE TRIGGER trg_c2c_attachment_capture AFTER INSERT ON public.msg_store_staging
FOR EACH ROW WHEN (NEW.type='c2c' AND coalesce(NEW.action,'')='' AND NEW.msg_type IN ('image','file')
    AND NEW.conv_seq>0 AND NEW.from_id>0 AND NEW.to_id>0 AND NEW.from_id<>NEW.to_id)
EXECUTE FUNCTION public.fn_c2c_attachment_capture('staging');
CREATE TRIGGER trg_c2c_attachment_capture AFTER INSERT ON public.msg_c2c
FOR EACH ROW WHEN (NEW.msg_type IN ('image','file') AND NEW.conv_seq>0
    AND NEW.from_id>0 AND NEW.to_id>0 AND NEW.from_id<>NEW.to_id)
EXECUTE FUNCTION public.fn_c2c_attachment_capture('delivery');
CREATE TRIGGER trg_c2c_attachment_capture AFTER INSERT ON public.msg_store
FOR EACH ROW WHEN (NEW.chat_type='c2c' AND NEW.msg_type IN ('image','file') AND NEW.conv_seq>0
    AND NEW.from_id>0 AND NEW.to_id>0 AND NEW.from_id<>NEW.to_id)
EXECUTE FUNCTION public.fn_c2c_attachment_capture('archive');

WITH messages AS (
    SELECT from_id,to_id,msg_id,conv_seq,payload
    FROM public.msg_store WHERE chat_type='c2c' AND msg_type IN ('image','file')
      AND conv_key='c2c:'||least(from_id,to_id)||':'||greatest(from_id,to_id)
    UNION ALL
    SELECT from_id,to_id,msg_id,conv_seq,payload
    FROM public.msg_c2c WHERE msg_type IN ('image','file')
    UNION ALL
    SELECT from_id,to_id,msg_id,conv_seq,
           CASE WHEN jsonb_typeof(payload)='string' THEN payload #>> '{}' ELSE payload::text END
    FROM public.msg_store_staging WHERE type='c2c' AND coalesce(action,'')='' AND msg_type IN ('image','file')
)
INSERT INTO public.c2c_attachment_ref
SELECT a.id,m.to_id,a.scope_ref,m.msg_id,m.conv_seq
FROM messages m JOIN public.attachment a
  ON a.scope='c2c' AND a.creator_user_id=m.from_id
 AND a.scope_ref='c2c:'||least(m.from_id,m.to_id)||':'||greatest(m.from_id,m.to_id)
 AND a.path=public.fn_c2c_attachment_key(m.payload)
WHERE m.from_id>0 AND m.to_id>0 AND m.from_id<>m.to_id AND m.conv_seq>0
ON CONFLICT DO NOTHING;
