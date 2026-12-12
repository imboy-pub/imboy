-- Protect initialized parent snapshots from writers that have not yet joined
-- the hold/mutate/publish protocol. Uninitialized groups retain existing rules.
CREATE FUNCTION public.fn_workspace_parent_authority_fence()
RETURNS trigger LANGUAGE plpgsql SET search_path=pg_catalog,public AS $$
DECLARE
    workspace_ids bigint[] := ARRAY[]::bigint[];
    organization_ids bigint[] := ARRAY[]::bigint[];
    user_ids bigint[];
    operation_token text := current_setting('imboy.workspace_parent_operation', true);
BEGIN
    IF TG_TABLE_NAME = 'workspace_member' THEN
        IF TG_OP <> 'INSERT' THEN
            workspace_ids := array_append(workspace_ids,OLD.workspace_id);
            user_ids := array_append(user_ids,OLD.user_id);
        END IF;
        IF TG_OP <> 'DELETE' THEN
            workspace_ids := array_append(workspace_ids,NEW.workspace_id);
            user_ids := array_append(user_ids,NEW.user_id);
        END IF;
    ELSIF TG_TABLE_NAME = 'organization_member' THEN
        IF TG_OP <> 'INSERT' THEN
            organization_ids := array_append(organization_ids,OLD.organization_id);
            user_ids := array_append(user_ids,OLD.user_id);
        END IF;
        IF TG_OP <> 'DELETE' THEN
            organization_ids := array_append(organization_ids,NEW.organization_id);
            user_ids := array_append(user_ids,NEW.user_id);
        END IF;
    ELSIF TG_TABLE_NAME = 'workspace' THEN
        workspace_ids := ARRAY[OLD.id];
    ELSE
        organization_ids := ARRAY[OLD.id];
    END IF;

    IF EXISTS (
        SELECT 1
        FROM public."group" g
        JOIN public.workspace w ON w.id=g.workspace_id
        JOIN public.msg_journal_c2g_cutover cutover ON cutover.group_id=g.id
        JOIN LATERAL (
            SELECT state,token
            FROM public.msg_journal_c2g_parent_authority_intent intent
            WHERE intent.group_id=g.id AND intent.cutover_epoch=cutover.cutover_epoch
            ORDER BY revision DESC LIMIT 1
        ) current_intent ON true
        WHERE g.scope='workspace'
          AND (w.id=ANY(workspace_ids) OR w.organization_id=ANY(organization_ids))
          AND (user_ids IS NULL OR EXISTS (
              SELECT 1 FROM public.group_member gm
              WHERE gm.group_id=g.id AND gm.status=1 AND gm.user_id=ANY(user_ids)
          ))
          AND (current_intent.state <> TG_ARGV[0] OR current_intent.token IS DISTINCT FROM operation_token)
    ) THEN
        RAISE EXCEPTION 'workspace parent authority must be held and staged before change'
            USING ERRCODE='55000';
    END IF;
    IF TG_OP = 'DELETE' THEN RETURN OLD; END IF;
    RETURN NEW;
END
$$;

CREATE TRIGGER trg_workspace_member_parent_hold
BEFORE INSERT OR DELETE OR UPDATE OF workspace_id,user_id,role,status ON public.workspace_member
FOR EACH ROW EXECUTE FUNCTION public.fn_workspace_parent_authority_fence('held');
CREATE CONSTRAINT TRIGGER trg_workspace_member_parent_ready
AFTER INSERT OR DELETE OR UPDATE OF workspace_id,user_id,role,status ON public.workspace_member
DEFERRABLE INITIALLY DEFERRED FOR EACH ROW EXECUTE FUNCTION public.fn_workspace_parent_authority_fence('ready');

CREATE TRIGGER trg_workspace_parent_hold
BEFORE DELETE OR UPDATE OF status,organization_id ON public.workspace
FOR EACH ROW EXECUTE FUNCTION public.fn_workspace_parent_authority_fence('held');
CREATE CONSTRAINT TRIGGER trg_workspace_parent_ready
AFTER DELETE OR UPDATE OF status,organization_id ON public.workspace
DEFERRABLE INITIALLY DEFERRED FOR EACH ROW EXECUTE FUNCTION public.fn_workspace_parent_authority_fence('ready');

CREATE TRIGGER trg_organization_member_parent_hold
BEFORE INSERT OR DELETE OR UPDATE OF organization_id,user_id,role,status ON public.organization_member
FOR EACH ROW EXECUTE FUNCTION public.fn_workspace_parent_authority_fence('held');
CREATE CONSTRAINT TRIGGER trg_organization_member_parent_ready
AFTER INSERT OR DELETE OR UPDATE OF organization_id,user_id,role,status ON public.organization_member
DEFERRABLE INITIALLY DEFERRED FOR EACH ROW EXECUTE FUNCTION public.fn_workspace_parent_authority_fence('ready');

CREATE TRIGGER trg_organization_parent_hold
BEFORE DELETE OR UPDATE OF status,owner_id ON public.organization
FOR EACH ROW EXECUTE FUNCTION public.fn_workspace_parent_authority_fence('held');
CREATE CONSTRAINT TRIGGER trg_organization_parent_ready
AFTER DELETE OR UPDATE OF status,owner_id ON public.organization
DEFERRABLE INITIALLY DEFERRED FOR EACH ROW EXECUTE FUNCTION public.fn_workspace_parent_authority_fence('ready');
