-- Timescale creates row-trigger clones on first writes into new chunks. The
-- supported unprivileged writer needs EXECUTE during that operation, but this
-- SECURITY DEFINER may never act on arbitrary user-created relations.
CREATE OR REPLACE FUNCTION public.fn_c2c_attachment_capture() RETURNS trigger
LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog, pg_temp AS $$
DECLARE
    conversation text;
    body text;
    parent_oid oid;
BEGIN
    IF TG_OP <> 'INSERT' OR TG_WHEN <> 'AFTER' OR TG_LEVEL <> 'ROW'
       OR TG_NAME <> 'trg_c2c_attachment_capture' OR TG_NARGS <> 1 THEN
        RAISE EXCEPTION 'invalid attachment capture trigger' USING ERRCODE = '42501';
    END IF;
    CASE TG_ARGV[0]
        WHEN 'staging' THEN parent_oid := 'public.msg_store_staging'::regclass;
        WHEN 'delivery' THEN parent_oid := 'public.msg_c2c'::regclass;
        WHEN 'archive' THEN parent_oid := 'public.msg_store'::regclass;
        ELSE RAISE EXCEPTION 'invalid attachment capture trigger' USING ERRCODE = '42501';
    END CASE;

    IF TG_RELID <> parent_oid THEN
        IF TG_ARGV[0] = 'staging' THEN
            RAISE EXCEPTION 'invalid attachment capture relation' USING ERRCODE = '42501';
        END IF;
        -- The protected extension catalog and PostgreSQL inheritance must
        -- independently bind this exact relation to the expected hypertable.
        -- A non-superuser who can alter this metadata is not a trusted caller.
        IF NOT EXISTS (SELECT 1 FROM pg_roles WHERE rolname = session_user AND rolsuper)
           AND EXISTS (
               SELECT 1 FROM pg_class c JOIN pg_namespace n ON n.oid=c.relnamespace
               CROSS JOIN pg_roles r
               WHERE c.oid IN ('_timescaledb_catalog.hypertable'::regclass,
                               '_timescaledb_catalog.chunk'::regclass)
                 AND (r.rolname=session_user OR pg_has_role(session_user::regrole::oid,r.oid,'SET'))
                 AND (r.rolsuper
                   OR pg_has_role(r.oid,c.relowner,'MEMBER')
                   OR pg_has_role(r.oid,n.nspowner,'MEMBER')
                   OR has_schema_privilege(r.oid,n.oid,'CREATE')
                   OR has_table_privilege(r.oid,c.oid,'INSERT,UPDATE,DELETE,TRUNCATE,TRIGGER')
                   OR has_any_column_privilege(r.oid,c.oid,'INSERT,UPDATE'))
           ) THEN
            RAISE EXCEPTION 'untrusted attachment capture catalog' USING ERRCODE = '42501';
        END IF;
        IF NOT EXISTS (
            SELECT 1 FROM _timescaledb_catalog.chunk ch
            JOIN _timescaledb_catalog.hypertable ht ON ht.id=ch.hypertable_id
            JOIN pg_class chunk_rel ON chunk_rel.oid=TG_RELID
            JOIN pg_namespace chunk_ns ON chunk_ns.oid=chunk_rel.relnamespace
            JOIN pg_class parent_rel ON parent_rel.oid=parent_oid
            JOIN pg_namespace parent_ns ON parent_ns.oid=parent_rel.relnamespace
            JOIN pg_inherits i ON i.inhrelid=chunk_rel.oid AND i.inhparent=parent_rel.oid
            WHERE ch.relid=TG_RELID AND chunk_rel.relkind='r'
              AND chunk_ns.nspname=ht.associated_schema_name
              AND (ht.schema_name,ht.table_name)=(parent_ns.nspname,parent_rel.relname)
        ) THEN
            RAISE EXCEPTION 'invalid attachment capture relation' USING ERRCODE = '42501';
        END IF;
    END IF;

    -- Recheck the original WHEN predicate here. EXECUTE never lets another
    -- trigger attached to a writable relation broaden the capture contract.
    IF NEW.msg_type IS NULL OR NEW.msg_type NOT IN ('image','file')
       OR NEW.conv_seq IS NULL OR NEW.conv_seq <= 0
       OR NEW.from_id IS NULL OR NEW.to_id IS NULL
       OR NEW.from_id <= 0 OR NEW.to_id <= 0 OR NEW.from_id=NEW.to_id THEN
        RETURN NEW;
    END IF;
    conversation := 'c2c:'||least(NEW.from_id,NEW.to_id)||':'||greatest(NEW.from_id,NEW.to_id);
    body := NEW.payload::text;
    IF TG_ARGV[0]='archive' THEN
        IF NEW.chat_type IS DISTINCT FROM 'c2c'
           OR NEW.conv_key IS DISTINCT FROM conversation THEN RETURN NEW; END IF;
    ELSIF TG_ARGV[0]='staging' THEN
        IF NEW.type IS DISTINCT FROM 'c2c' OR coalesce(NEW.action,'')<>'' THEN RETURN NEW; END IF;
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
REVOKE ALL ON FUNCTION public.fn_c2c_attachment_capture() FROM PUBLIC;
GRANT EXECUTE ON FUNCTION public.fn_c2c_attachment_capture() TO v5_app_runtime;
