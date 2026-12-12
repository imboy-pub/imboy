CREATE FUNCTION public.fn_channel_parent_authority_fence()
RETURNS trigger LANGUAGE plpgsql SET search_path=pg_catalog,public AS $$
DECLARE
    channel_ids bigint[] := ARRAY[]::bigint[];
    old_relevant boolean := false;
    new_relevant boolean := false;
    operation_token text := current_setting('imboy.workspace_parent_operation', true);
BEGIN
    IF TG_TABLE_NAME='channel' THEN
        old_relevant := TG_OP<>'INSERT';
        new_relevant := TG_OP<>'DELETE';
        IF old_relevant THEN channel_ids := array_append(channel_ids,OLD.id); END IF;
        IF new_relevant THEN channel_ids := array_append(channel_ids,NEW.id); END IF;
    ELSE
        IF TG_TABLE_NAME='channel_admin' THEN
            IF TG_OP<>'INSERT' THEN old_relevant := OLD.role>=2; END IF;
            IF TG_OP<>'DELETE' THEN new_relevant := NEW.role>=2; END IF;
        ELSE
            IF TG_OP<>'INSERT' THEN old_relevant := OLD.status=1; END IF;
            IF TG_OP<>'DELETE' THEN new_relevant := NEW.status=1; END IF;
        END IF;
        IF old_relevant THEN channel_ids := array_append(channel_ids,OLD.channel_id); END IF;
        IF new_relevant THEN channel_ids := array_append(channel_ids,NEW.channel_id); END IF;
        IF TG_WHEN='BEFORE' THEN
            PERFORM id FROM public.channel
            WHERE id=ANY(channel_ids) AND discussion_group_id IS NOT NULL ORDER BY id FOR UPDATE;
        END IF;
    END IF;

    IF EXISTS (
        SELECT 1 FROM public.channel c
        JOIN public.msg_journal_c2g_cutover cutover ON cutover.group_id=c.discussion_group_id
        JOIN LATERAL (
            SELECT state,token FROM public.msg_journal_c2g_parent_authority_intent i
            WHERE i.group_id=cutover.group_id AND i.cutover_epoch=cutover.cutover_epoch
            ORDER BY revision DESC LIMIT 1
        ) intent ON true
        WHERE c.id=ANY(channel_ids)
          AND (intent.state<>TG_ARGV[0] OR intent.token IS DISTINCT FROM operation_token)
    ) THEN
        RAISE EXCEPTION 'channel discussion parent authority must be held and staged before change'
            USING ERRCODE='55000';
    END IF;
    IF TG_OP='DELETE' THEN RETURN OLD; END IF;
    RETURN NEW;
END
$$;

CREATE TRIGGER trg_channel_discussion_parent_hold
BEFORE UPDATE OF status,scope,access_type,creator_uid,workspace_id ON public.channel
FOR EACH ROW EXECUTE FUNCTION public.fn_channel_parent_authority_fence('held');
CREATE CONSTRAINT TRIGGER trg_channel_discussion_parent_ready
AFTER UPDATE OF status,scope,access_type,creator_uid,workspace_id ON public.channel
DEFERRABLE INITIALLY DEFERRED FOR EACH ROW EXECUTE FUNCTION public.fn_channel_parent_authority_fence('ready');

CREATE TRIGGER trg_channel_subscription_parent_hold
BEFORE INSERT OR DELETE OR UPDATE OF channel_id,user_id,status ON public.channel_subscription
FOR EACH ROW EXECUTE FUNCTION public.fn_channel_parent_authority_fence('held');
CREATE CONSTRAINT TRIGGER trg_channel_subscription_parent_ready
AFTER INSERT OR DELETE OR UPDATE OF channel_id,user_id,status ON public.channel_subscription
DEFERRABLE INITIALLY DEFERRED FOR EACH ROW EXECUTE FUNCTION public.fn_channel_parent_authority_fence('ready');

CREATE TRIGGER trg_channel_admin_parent_hold
BEFORE INSERT OR DELETE OR UPDATE OF channel_id,user_id,role ON public.channel_admin
FOR EACH ROW EXECUTE FUNCTION public.fn_channel_parent_authority_fence('held');
CREATE CONSTRAINT TRIGGER trg_channel_admin_parent_ready
AFTER INSERT OR DELETE OR UPDATE OF channel_id,user_id,role ON public.channel_admin
DEFERRABLE INITIALLY DEFERRED FOR EACH ROW EXECUTE FUNCTION public.fn_channel_parent_authority_fence('ready');

CREATE TRIGGER trg_channel_order_parent_hold
BEFORE INSERT OR DELETE OR UPDATE OF channel_id,user_id,status,subscription_end_at ON public.channel_order
FOR EACH ROW EXECUTE FUNCTION public.fn_channel_parent_authority_fence('held');
CREATE CONSTRAINT TRIGGER trg_channel_order_parent_ready
AFTER INSERT OR DELETE OR UPDATE OF channel_id,user_id,status,subscription_end_at ON public.channel_order
DEFERRABLE INITIALLY DEFERRED FOR EACH ROW EXECUTE FUNCTION public.fn_channel_parent_authority_fence('ready');
